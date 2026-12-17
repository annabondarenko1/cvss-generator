"""Чтение модели CVSS (.mdl, формат CR2) и запись текстового входа для решателя.

Файл .mdl зашифрован простым XOR. Внутри: узлы, сосуды (с названиями), сеточные
значения давления и скорости в каждом сосуде и сохранённое состояние сердца.
Текстовый файл .dat, который пишет `Network.write_dat`, читает solver/bin/cvss_run.exe.
"""
from __future__ import annotations

import csv
import struct
from dataclasses import dataclass, field
from pathlib import Path

import numpy as np

NODE_FMT = '<3f3ifi13f'      # x y z, Type TypeBP CentBP, Diff, Prizn, 13 параметров граничного узла
NODE_SIZE = 164
EDGE_FMT = '<3i3f2i12f2if'   # beg end Type, центр xyz, TypeAV Grid, 12 вещественных, ID QDir, VisRad
EDGE_HEAD = 164

# Номера полей сосуда в строке .dat (так её читает решатель)
BEG, END, TYPE, TYPEAV, GRID = 0, 1, 2, 3, 4
PINIT, UINIT, QINIT, SINIT, LENG, COSZ, SMIN, SMAX, PMIN, PMAX, KAPMIN, KAPMAX, ID = range(5, 18)
FIELD = {'SInit': SINIT, 'SMin': SMIN, 'SMax': SMAX, 'PMin': PMIN, 'PMax': PMAX, 'Leng': LENG}
NODE_DIFF = 1                # номер поля Diff в строке узла .dat


def f32(x: float) -> float:
    """Округление до одинарной точности, как хранит значения CVSS."""
    return float(np.float32(x))


@dataclass
class Network:
    nodes: list            # [Type, Diff, Prizn, 13 чисел] на каждый узел
    links: list            # 18 чисел на каждый сосуд (см. константы выше)
    names: list            # название каждого сосуда
    node_extra: list       # (TypeBP, CentBP) для каждого узла
    state: tuple           # t, V сердца, фаза, давление почки
    points: list           # [(u, p), ...] в каждом сосуде
    source: Path | None = None
    changed: dict = field(default_factory=dict)

    @property
    def n_links(self) -> int:
        return len(self.links)

    def copy(self) -> 'Network':
        return Network([list(n) for n in self.nodes], [list(l) for l in self.links], self.names,
                       self.node_extra, self.state, self.points, self.source)

    def write_dat(self, path: Path) -> None:
        out = [f'{len(self.nodes)} {len(self.links)}']
        out += [' '.join(map(str, n)) for n in self.nodes]
        out += [' '.join(map(str, l)) for l in self.links]
        out.append(' '.join(map(str, self.state)))
        for grid in self.points:
            out += [f'{u} {p}' for u, p in grid]
        Path(path).write_text('\n'.join(out) + '\n', encoding='ascii')

    def vessel_table(self) -> list[dict]:
        rows = []
        for j, (l, name) in enumerate(zip(self.links, self.names), 1):
            rows.append({
                'vessel': j, 'name': name, 'type': l[TYPE], 'id': l[ID],
                'kind': {1: 'artery', 2: 'vein'}.get(l[TYPEAV], str(l[TYPEAV])),
                'node_beg': l[BEG], 'node_end': l[END], 'grid': l[GRID],
                'leng': round(l[LENG], 5), 'sinit': round(l[SINIT], 5),
                'smin': round(l[SMIN], 5), 'smax': round(l[SMAX], 5),
            })
        return rows


def _decode(raw: bytes) -> bytes:
    if raw[4:17] != b'CR2 CVSS Data':
        raise ValueError('это не модель CVSS формата CR2 (ожидается заголовок "CR2 CVSS Data")')
    return (np.frombuffer(raw, 'u1') ^ ((np.arange(len(raw)) - 17).astype('u1') ^ 85)).tobytes()


def read_mdl(path: str | Path) -> Network:
    path = Path(path)
    buf = _decode(path.read_bytes())
    count = struct.unpack_from('<i', buf, 17)[0]
    nodes, extra = [], []
    for i in range(count):
        v = struct.unpack_from(NODE_FMT, buf, 21 + i * NODE_SIZE)
        nodes.append([v[3], v[6], v[7], *v[8:]])
        extra.append((v[4], v[5]))
    off = 21 + NODE_SIZE * count
    nl = struct.unpack_from('<i', buf, off)[0]
    off += 4
    links, names, points = [], [], []
    for _ in range(nl):
        e = struct.unpack_from(EDGE_FMT, buf, off)
        if not (1 <= e[0] <= count and 1 <= e[1] <= count):
            raise ValueError(f'не удалось разобрать сосуд в {path}')
        ln = struct.unpack_from('<i', buf, off + EDGE_HEAD)[0]
        names.append(buf[off + EDGE_HEAD + 4: off + EDGE_HEAD + 4 + ln].decode('cp1251', 'replace').strip())
        off += EDGE_HEAD + 4 + ln
        grid = struct.unpack_from('<i', buf, off)[0]
        if grid != e[7] + 1:
            raise ValueError(f'неожиданная сетка сосуда в {path}')
        off += 4
        points.append([struct.unpack_from('<ff', buf, off + 40 * k) for k in range(grid)])
        off += 40 * grid
        links.append([e[0], e[1], e[2], e[6], e[7], *e[8:21]])
    state = struct.unpack_from('<4f', buf, off)
    return Network(nodes, links, names, extra, state, points, path)


def write_vessels_csv(net: Network, path: Path) -> None:
    rows = net.vessel_table()
    with open(path, 'w', encoding='utf-8-sig', newline='') as fh:
        w = csv.DictWriter(fh, list(rows[0]))
        w.writeheader()
        w.writerows(rows)
