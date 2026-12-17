"""Подготовка серии и расчёт моделей решателем solver/bin/cvss_run.exe."""
from __future__ import annotations

import concurrent.futures as cf
import csv
import datetime as dt
import hashlib
import json
import os
import shutil
import subprocess
import sys
import time
from pathlib import Path

import numpy as np
import yaml

from . import variations as V
from .config import ROOT, resolve
from .model import GRID, Network, read_mdl
from .sampling import make_plan

SOLVERS = {'original': ROOT / 'solver/bin/cvss_run.exe', 'cyclefix': ROOT / 'solver/bin/cvss_run_cyclefix.exe'}


def compact(nums) -> str:
    """[1,2,3,7,9,10] -> '1-3,7,9-10'"""
    nums, out, i = sorted(nums), [], 0
    while i < len(nums):
        j = i
        while j + 1 < len(nums) and nums[j + 1] == nums[j] + 1:
            j += 1
        out.append(str(nums[i]) if i == j else f'{nums[i]}-{nums[j]}')
        i = j + 1
    return ','.join(out)


def sha256(path: Path) -> str:
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def measure_sites(net: Network, measure: dict, override: str | None = None) -> list[tuple[int, int]]:
    """Точки записи: [(номер сосуда, номер точки на сосуде)]."""
    vessels = measure['vessels']
    if override:
        vessels = [x for x in override.split(',') if x.strip()]
    vs = []
    for item in vessels:   # порядок как в конфиге, диапазоны "26-30" раскрываются
        for x in sorted(V.parse_vessel_list([item], net.n_links)):
            if x not in vs:
                vs.append(x)
    points = measure.get('point', 'middle')
    out = []
    for v in vs:
        grid = net.links[v - 1][GRID]
        for p in (points if isinstance(points, list) else [points]):
            k = {'middle': grid // 2, 'start': 0, 'end': grid}.get(p, p)
            k = int(k)
            if not 0 <= k <= grid:
                raise ValueError(f'точка {k} вне сосуда {v} (у него точки 0..{grid})')
            out.append((v, k))
    return out


class Series:
    def __init__(self, cfg: dict, sites_override: str | None = None):
        self.cfg = cfg
        self.out = Path(cfg['output'])
        self.base_path = resolve(cfg['base_model'], resolve(cfg['_path']).parent)
        self.base = read_mdl(self.base_path)
        self.plan, self.names = make_plan(cfg)
        self.sites = measure_sites(self.base, cfg['measure'], sites_override)
        self.groups = {g['name']: g for g in cfg['groups']}
        self._where = {}

    # ---------- построение одной модели ----------
    def variations_for(self, row):
        vs = list(self.cfg['variations'])
        if row['group'] in self.groups:
            vs += self.groups[row['group']]['variations']
        return vs

    def targets(self, v):
        key = v['name']
        if key not in self._where:
            vessels = V.select_vessels(self.base, v['where'])
            nodes = V.select_nodes(self.base, v['where']) if 'Diff' in v['parameter'] else []
            self._where[key] = (vessels, nodes)
        return self._where[key]

    def build(self, row):
        net = self.base.copy()
        ops = []
        for v in self.variations_for(row):
            k = float(row[v['name']])
            vessels, nodes = self.targets(v)
            for p in v['parameter']:
                n = V.apply(net, p, k, vessels, nodes) if k != 1.0 else 0
                ops.append({'id': row['id'], 'group': row['group'], 'variation': v['name'], 'parameter': p,
                            'multiplier': k, 'where': json.dumps(v['where'], ensure_ascii=False),
                            'n_targets': len(nodes) if p == 'Diff' else len(vessels),
                            'targets': ('nodes ' + compact(nodes)) if p == 'Diff' else compact(vessels)})
        return net, ops

    # ---------- файлы серии ----------
    def write_plan(self, force=False):
        self.out.mkdir(parents=True, exist_ok=True)
        fields = ['id', 'group', 'role'] + self.names
        plan_csv = self.out / 'plan.csv'
        text = _csv_text(fields, self.plan)
        sites_txt = _csv_text(['vessel', 'point', 'name'],
                              [{'vessel': v, 'point': p, 'name': self.base.names[v - 1]} for v, p in self.sites])
        if plan_csv.exists() and not force:
            old = plan_csv.read_text(encoding='utf-8-sig')
            old_sites = (self.out / 'sites.csv').read_text(encoding='utf-8-sig') if (self.out / 'sites.csv').exists() else ''
            if old != text or old_sites != sites_txt:
                raise SystemExit(f'В {self.out} уже есть серия с другим планом или другими сосудами измерения.\n'
                                 'Дай серии новое name в YAML или запусти с --force (старые результаты будут удалены).')
        if force:
            for d in ('data', 'failed'):
                shutil.rmtree(self.out / d, ignore_errors=True)
        plan_csv.write_text(text, encoding='utf-8-sig')
        (self.out / 'sites.csv').write_text(sites_txt, encoding='utf-8-sig')
        all_ops, problems = [], {}
        for row in self.plan:
            net, ops = self.build(row)
            all_ops += ops
            bad = V.check(net)
            if bad:
                problems[row['id']] = bad
        (self.out / 'operations.csv').write_text(
            _csv_text(['id', 'group', 'variation', 'parameter', 'multiplier', 'where', 'n_targets', 'targets'], all_ops),
            encoding='utf-8-sig')
        cfg = {k: v for k, v in self.cfg.items() if not k.startswith('_')}
        (self.out / 'config.yaml').write_text(yaml.safe_dump(cfg, allow_unicode=True, sort_keys=False), encoding='utf-8')
        return problems

    def write_info(self):
        sim = self.cfg['simulation']
        info = {
            'created': dt.datetime.now().isoformat(timespec='seconds'),
            'config': self.cfg['_path'],
            'base_model': str(self.base_path), 'base_model_sha256': sha256(self.base_path),
            'base_state_t': self.base.state[0],
            'solver': sim['solver'], 'solver_sha256': sha256(SOLVERS[sim['solver']]),
            'python': sys.version.split()[0], 'numpy': np.__version__,
        }
        (self.out / 'run_info.json').write_text(json.dumps(info, ensure_ascii=False, indent=2), encoding='utf-8')

    # ---------- расчёт ----------
    def run(self, workers=None, limit=None, retry_failed=False, force=False):
        problems = self.write_plan(force)
        self.write_info()
        sim = self.cfg['simulation']
        exe = SOLVERS[sim['solver']]
        if not exe.exists():
            raise SystemExit(f'Нет решателя {exe}. Собери его: python solver/build.py')
        data, failed, tmp = self.out / 'data', self.out / 'failed', self.out / 'tmp'
        for d in (data, failed, tmp):
            d.mkdir(exist_ok=True)
        (tmp / 'sites.txt').write_text(f'{len(self.sites)}\n' + ''.join(f'{v} {p}\n' for v, p in self.sites))
        todo = []
        for row in self.plan:
            name = f'{row["id"]:04d}'
            if row['id'] in problems:
                (failed / f'{name}.txt').write_text('INVALID\n' + '\n'.join(problems[row['id']]), encoding='utf-8')
                continue
            if (data / f'{name}.npz').exists():
                continue
            if (failed / f'{name}.txt').exists() and not retry_failed:
                continue
            todo.append(row)
        if limit:
            todo = todo[:int(limit)]
        n_done = len(list(data.glob('*.npz')))
        print(f'Серия {self.cfg["name"]}: {len(self.plan)} моделей, готово {n_done}, '
              f'к расчёту {len(todo)}, некорректных {len(problems)}. Папка: {self.out}')
        if problems:
            print('  Некорректные модели (не считаются), причины в failed/:', ', '.join(map(str, list(problems)[:20])))
        steps = round(sim['duration'] / sim['dt'])
        skip = round(sim['record_from'] / sim['dt'])
        mode = 1 if sim['start'] == 'continue' else 0
        t0 = self.base.state[0] if mode == 1 else 0.0
        workers = int(workers or sim['workers'])
        start, finished = time.monotonic(), 0

        def one(row):
            name = f'{row["id"]:04d}'
            t = time.monotonic()
            net, _ = self.build(row)
            dat, sig, hrt = tmp / f'{name}.dat', tmp / f'{name}_s.csv', tmp / f'{name}_h.csv'
            net.write_dat(dat)
            flags = 0
            if os.name == 'nt':
                flags = subprocess.BELOW_NORMAL_PRIORITY_CLASS | subprocess.CREATE_NO_WINDOW
            r = subprocess.run([str(exe), dat.name, 'sites.txt', sig.name, hrt.name, str(steps), repr(float(sim['dt'])),
                                str(mode), str(int(sim['record_every'])), str(skip)],
                               cwd=tmp, capture_output=True, text=True, errors='replace', creationflags=flags)
            dat.unlink(missing_ok=True)
            try:
                if r.returncode:
                    msg = ' '.join(l.strip() for l in r.stdout.splitlines() if 'ERROR' in l) or r.stdout[-500:] + r.stderr[-500:]
                    (failed / f'{name}.txt').write_text(f'SOLVER {msg}\n', encoding='utf-8')
                    return f'модель {name}: ОШИБКА решателя ({msg})'
                save_npz(sig, hrt, data / f'{name}.npz', len(self.sites), t0)
                return f'модель {name}: {time.monotonic() - t:.0f} с'
            except RuntimeError as e:
                (failed / f'{name}.txt').write_text(f'OUTPUT {e}\n', encoding='utf-8')
                return f'модель {name}: ОШИБКА ({e})'
            finally:
                sig.unlink(missing_ok=True)
                hrt.unlink(missing_ok=True)

        with cf.ThreadPoolExecutor(max(1, workers)) as pool:
            for f in cf.as_completed([pool.submit(one, r) for r in todo]):
                finished += 1
                left = (time.monotonic() - start) / finished * (len(todo) - finished)
                print(f'[{finished}/{len(todo)}] {f.result()}; осталось около {left / 60:.0f} мин', flush=True)
        shutil.rmtree(tmp, ignore_errors=True)
        n_ok = len(list(data.glob('*.npz')))
        n_bad = len(list(failed.glob('*.txt')))
        print(f'Итого: посчитано {n_ok} из {len(self.plan)}, с ошибкой {n_bad}.')
        if n_ok:
            print(f'Дальше: python -m cvssgen collect {self.out}')


def save_npz(sig: Path, hrt: Path, target: Path, n_sites: int, t0: float):
    try:
        a = np.loadtxt(sig, delimiter=',', skiprows=1, ndmin=2)
        h = np.loadtxt(hrt, delimiter=',', skiprows=1, ndmin=2)
    except ValueError as e:
        raise RuntimeError(f'не удалось прочитать вывод решателя: {e}') from None
    if len(a) != n_sites * len(h):
        raise RuntimeError(f'{sig.name}: неполная запись')
    a = a.reshape(len(h), n_sites, 7)
    if not np.isfinite(a).all():
        raise RuntimeError(f'{sig.name}: в сигналах есть NaN/inf')
    tmp = target.with_suffix('.part.npz')
    np.savez_compressed(tmp, t=a[:, 0, 0] - t0, P=a[..., 3].astype('f4'), U=a[..., 4].astype('f4'),
                        S=a[..., 5].astype('f4'), Q=a[..., 6].astype('f4'),
                        V_heart=h[:, 6].astype('f4'), Q_heart=h[:, 7].astype('f4'),
                        sites=a[0, :, 1:3].astype('i4'))
    tmp.replace(target)


def _csv_text(fields, rows) -> str:
    import io
    buf = io.StringIO()
    w = csv.DictWriter(buf, fields, extrasaction='ignore', lineterminator='\n')
    w.writeheader()
    w.writerows(rows)
    return buf.getvalue()
