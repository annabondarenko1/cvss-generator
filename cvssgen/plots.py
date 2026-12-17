"""Простые графики серии: сигнал в выбранных сосудах у всех моделей."""
from __future__ import annotations

from pathlib import Path

import numpy as np

from .collect import read_plan, read_sites

LABEL = {'P': 'давление', 'Q': 'расход', 'U': 'скорость', 'S': 'площадь сечения'}


def plot(run: Path, signal='P', vessels=None, seconds=3.0, max_models=60):
    import matplotlib
    matplotlib.use('Agg')
    import matplotlib.pyplot as plt

    run = Path(run)
    rows, _ = read_plan(run)
    sites = read_sites(run)
    want = None if not vessels else {int(x) for x in str(vessels).split(',')}
    out = run / 'plots'
    out.mkdir(exist_ok=True)
    files = sorted((run / 'data').glob('*.npz'))[:max_models]
    if not files:
        raise SystemExit('Нет посчитанных моделей.')
    group = {f'{int(r["id"]):04d}': r['group'] for r in rows}
    colors = {g: f'C{i}' for i, g in enumerate(dict.fromkeys(group.values()))}
    data = [(f.stem, np.load(f)) for f in files]
    made = []
    for i, (v, p, name) in enumerate(sites):
        if want and v not in want:
            continue
        fig, ax = plt.subplots(figsize=(9, 4))
        seen = set()
        for stem, d in data:
            t = d['t']
            m = t >= t[-1] - seconds
            g = group.get(stem, '')
            ax.plot(t[m], d[signal][m, i], lw=.8, color=colors.get(g, 'C0'), alpha=.7,
                    label=g if g not in seen and len(colors) > 1 else None)
            seen.add(g)
        ax.set_xlabel('время от старта, с')
        ax.set_ylabel(f'{LABEL.get(signal, signal)} ({signal})')
        ax.set_title(f'сосуд {v}, точка {p}: {name[:70]}', fontsize=9)
        if len(colors) > 1:
            ax.legend(fontsize=8)
        fig.tight_layout()
        f = out / f'{signal}_vessel{v}_point{p}.png'
        fig.savefig(f, dpi=150)
        plt.close(fig)
        made.append(f)
    for f in made:
        print(f)
