"""Сбор посчитанной серии в один набор данных и простые показатели."""
from __future__ import annotations

import csv
from pathlib import Path

import numpy as np

CHANNELS = ['P', 'U', 'S', 'Q']


def read_plan(run: Path):
    with open(run / 'plan.csv', encoding='utf-8-sig', newline='') as fh:
        rows = list(csv.DictReader(fh))
    names = [c for c in rows[0] if c not in ('id', 'group', 'role')] if rows else []
    return rows, names


def read_sites(run: Path):
    with open(run / 'sites.csv', encoding='utf-8-sig', newline='') as fh:
        return [(int(r['vessel']), int(r['point']), r['name']) for r in csv.DictReader(fh)]


def status(run: Path) -> list[dict]:
    rows, _ = read_plan(run)
    out = []
    for r in rows:
        name = f'{int(r["id"]):04d}'
        if (run / 'data' / f'{name}.npz').exists():
            s, why = 'ok', ''
        elif (run / 'failed' / f'{name}.txt').exists():
            s, why = 'failed', (run / 'failed' / f'{name}.txt').read_text(encoding='utf-8').strip().replace('\n', ' | ')
        else:
            s, why = 'not_computed', ''
        out.append({'id': r['id'], 'group': r['group'], 'role': r['role'], 'status': s, 'reason': why})
    return out


def collect(run: Path, window: float = 0.8) -> None:
    """dataset.npz (все модели, все сигналы) и summary.csv (показатели за последние window секунд)."""
    run = Path(run)
    rows, names = read_plan(run)
    sites = read_sites(run)
    st = status(run)
    with open(run / 'status.csv', 'w', encoding='utf-8-sig', newline='') as fh:
        w = csv.DictWriter(fh, list(st[0]))
        w.writeheader()
        w.writerows(st)
    ok = [r for r, s in zip(rows, st) if s['status'] == 'ok']
    if not ok:
        raise SystemExit('Нет ни одной посчитанной модели.')
    X, t = [], None
    summary = []
    for r in ok:
        d = np.load(run / 'data' / f'{int(r["id"]):04d}.npz')
        if t is None:
            t = d['t']
        X.append(np.stack([d[c] for c in CHANNELS], -1))
        last = d['t'] >= d['t'][-1] - window + 1e-9
        s = {k: r[k] for k in ('id', 'group', 'role')}
        s.update({n: r[n] for n in names})
        for i, (v, p, _) in enumerate(sites):
            P, Q = d['P'][last, i], d['Q'][last, i]
            s[f'v{v}_p{p}_P_max'] = round(float(P.max()), 5)
            s[f'v{v}_p{p}_P_min'] = round(float(P.min()), 5)
            s[f'v{v}_p{p}_P_mean'] = round(float(P.mean()), 5)
            s[f'v{v}_p{p}_P_pulse'] = round(float(P.max() - P.min()), 5)
            s[f'v{v}_p{p}_Q_mean'] = round(float(Q.mean()), 5)
        summary.append(s)
    np.savez_compressed(
        run / 'dataset.npz', X=np.stack(X).astype('f4'), t=t, channels=np.array(CHANNELS),
        ids=np.array([int(r['id']) for r in ok]), params=np.array([[float(r[n]) for n in names] for r in ok], 'f8'),
        param_names=np.array(names), groups=np.array([r['group'] for r in ok]), roles=np.array([r['role'] for r in ok]),
        sites=np.array([(v, p) for v, p, _ in sites]), site_names=np.array([n for _, _, n in sites]))
    with open(run / 'summary.csv', 'w', encoding='utf-8-sig', newline='') as fh:
        w = csv.DictWriter(fh, list(summary[0]))
        w.writeheader()
        w.writerows(summary)
    bad = sum(s['status'] == 'failed' for s in st)
    print(f'{run / "dataset.npz"}: X {np.stack(X).shape} = модели x время x точки x (P, U, S, Q)')
    print(f'{run / "summary.csv"}: показатели за последние {window} с;  {run / "status.csv"}: ok {len(ok)}, ошибок {bad}')
