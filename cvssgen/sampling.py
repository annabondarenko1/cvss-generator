"""План серии: какие множители получает каждая модель.

Способы (sampling.method):
  random         каждый множитель случайно и независимо из своего распределения;
  lhs            латинский гиперкуб: то же распределение, но диапазон каждого
                 параметра покрыт равномерно (меньше пустот при малом n);
  grid           полная сетка (cross grid): все сочетания значений values;
  one_at_a_time  по одному: меняется одна вариация, остальные = 1;
  table          множители берутся из CSV-таблицы.
"""
from __future__ import annotations

import csv
import itertools
import math
from statistics import NormalDist

import numpy as np

from .config import resolve


def _num(x) -> float:
    return float(x)


def grid_values(v: dict) -> list[float]:
    if 'values' in v:
        return [_num(x) for x in v['values']]
    if 'range' in v:
        r = v['range']
        lo, hi = _num(r['low']), _num(r['high'])
        if 'num' in r:
            return [round(x, 10) for x in np.linspace(lo, hi, int(r['num']))]
        step = _num(r['step'])
        n = int(math.floor((hi - lo) / step + 1e-9)) + 1
        return [round(lo + i * step, 10) for i in range(n)]
    m = v.get('multiplier')
    if isinstance(m, (int, float)):
        return [float(m)]
    if isinstance(m, list):
        return [_num(x) for x in m]
    if isinstance(m, dict) and m.get('distribution', 'constant') == 'constant':
        return [_num(m['value'])]
    raise ValueError(f'вариация {v["name"]}: для grid и one_at_a_time нужны values: [...] или range: {{low, high, num}}')


def _truncated(dist: NormalDist, lo, hi, u: float) -> float:
    a = dist.cdf(_num(lo)) if lo is not None else 0.0
    b = dist.cdf(_num(hi)) if hi is not None else 1.0
    q = min(max(a + (b - a) * u, 1e-12), 1 - 1e-12)
    return dist.inv_cdf(q)


def from_uniform(v: dict, u: float) -> float:
    """Множитель по числу u из (0, 1): обратная функция распределения."""
    if 'multiplier' not in v:
        if 'values' in v:
            m = list(v['values'])
        elif 'range' in v:
            m = {'distribution': 'uniform', 'low': v['range']['low'], 'high': v['range']['high']}
        else:
            raise ValueError(f'вариация {v["name"]}: нет multiplier (или values / range)')
    else:
        m = v['multiplier']
    if isinstance(m, (int, float)):
        return float(m)
    if isinstance(m, list):
        return _num(m[min(int(u * len(m)), len(m) - 1)])
    d = m.get('distribution', 'constant')
    if d == 'constant':
        return _num(m['value'])
    if d == 'choice':
        vals = list(m['values'])
        return _num(vals[min(int(u * len(vals)), len(vals) - 1)])
    if d == 'uniform':
        return _num(m['low']) + (_num(m['high']) - _num(m['low'])) * u
    if d == 'loguniform':
        a, b = math.log(_num(m['low'])), math.log(_num(m['high']))
        return math.exp(a + (b - a) * u)
    if d == 'normal':
        sd = _num(m.get('sd', m.get('std')))
        return _truncated(NormalDist(_num(m.get('mean', 1.0)), sd), m.get('min'), m.get('max'), u)
    if d == 'lognormal':
        dist = NormalDist(math.log(_num(m.get('median', 1.0))), _num(m['sigma']))
        lo = math.log(_num(m['min'])) if m.get('min') is not None else None
        hi = math.log(_num(m['max'])) if m.get('max') is not None else None
        return math.exp(_truncated(dist, lo, hi, u))
    raise ValueError(f'вариация {v["name"]}: неизвестное распределение {d!r} '
                     '(есть constant, choice, uniform, loguniform, normal, lognormal)')


def _group_rows(cfg: dict, g: dict, rng: np.random.Generator) -> list[dict]:
    vs = cfg['variations'] + g['variations']
    method = cfg['sampling']['method']
    names = [v['name'] for v in vs]
    rows = []
    if method in ('random', 'lhs'):
        n = g.get('n')
        if not n:
            raise ValueError(f'для {method} нужно число моделей: sampling.n или n у группы')
        n = int(n)
        if method == 'lhs':
            u = np.stack([(rng.permutation(n) + rng.random(n)) / n for _ in vs], 1) if vs else np.zeros((n, 0))
        else:
            u = rng.random((n, len(vs)))
        for i in range(n):
            row = {}
            for j, v in enumerate(vs):
                p = float(v.get('apply_probability', 1.0))
                applied = p >= 1 or rng.random() < p
                row[v['name']] = round(from_uniform(v, float(u[i, j])), 8) if applied else 1.0
            rows.append(row)
    elif method == 'grid':
        lists = [grid_values(v) for v in vs]
        rows = [dict(zip(names, combo)) for combo in itertools.product(*lists)]
    elif method == 'one_at_a_time':
        lists = [grid_values(v) for v in vs]
        # постоянный multiplier: 0.8 действует на все модели, values / range перебираются по одному
        const = [('values' not in v and 'range' not in v) for v in vs]
        fixed = {v['name']: (vals[0] if c else 1.0) for v, vals, c in zip(vs, lists, const)}
        for v, vals, c in zip(vs, lists, const):
            if c:
                continue
            for x in vals:
                if x == 1.0:
                    continue   # модель без изменений добавляет include_base
                rows.append({**fixed, v['name']: x})
    elif method == 'table':
        path = resolve(cfg['sampling'].get('table') or g.get('table'), resolve(cfg['_path']).parent)
        with open(path, encoding='utf-8-sig', newline='') as fh:
            for r in csv.DictReader(fh):
                if 'group' in r and r['group'] and len(cfg['groups']) > 1 and r['group'] != g['name']:
                    continue
                missing = [n for n in names if n not in r]
                if missing:
                    raise ValueError(f'в таблице {path} нет столбцов {missing}')
                rows.append({n: float(r[n]) for n in names})
    for r in rows:
        r['group'] = g['name']
    return rows


def make_plan(cfg: dict) -> tuple[list[dict], list[str]]:
    """Строки плана (id, group, role, множители) и список имён всех вариаций."""
    rng = np.random.default_rng(int(cfg['seed']))
    s = cfg['sampling']
    all_names = [v['name'] for v in cfg['variations']]
    for g in cfg['groups']:
        all_names += [v['name'] for v in g['variations']]
    rows = []
    for g in cfg['groups']:
        part = _group_rows(cfg, g, rng)
        frac = float(s.get('test_fraction') or 0)
        test = set(rng.permutation(len(part))[:round(frac * len(part))].tolist()) if frac else set()
        for i, r in enumerate(part):
            r['role'] = 'test' if i in test else 'train'
        rows += part
    plan = []
    if s.get('include_base'):
        plan.append({'id': 0, 'group': 'base', 'role': 'control'})
    for i, r in enumerate(rows, 1):
        plan.append({'id': i, **r})
    for r in plan:
        for n in all_names:
            r.setdefault(n, 1.0)
    return plan, all_names
