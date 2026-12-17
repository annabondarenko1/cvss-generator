"""Изменение параметров модели: какие параметры и на каких сосудах.

Параметр умножается на множитель (как в сценарии клонирования CVSS):
  SInit, SMin, SMax, PMin, PMax, Leng   - поля сосуда, как в CVSS;
  Diff                                  - коэффициент диффузии тканей (узлы Type = 2);
  area        - площадь сечения: SInit, SMin и SMax умножаются на одно число;
  diameter    - диаметр: площадь умножается на квадрат множителя (сужение 50 % = 0.5);
  compliance  - растяжимость: SInit не меняется, SMin и SMax отодвигаются от него
                (SMax - SInit и SInit - SMin умножаются на множитель).
"""
from __future__ import annotations

from .model import FIELD, ID, NODE_DIFF, SINIT, SMAX, SMIN, PMIN, PMAX, LENG, TYPE, TYPEAV, Network, f32

PARAMETERS = ['SInit', 'SMin', 'SMax', 'PMin', 'PMax', 'Leng', 'Diff', 'area', 'diameter', 'compliance']
_CANON = {p.lower(): p for p in PARAMETERS}


def canon_parameter(name: str) -> str:
    p = _CANON.get(str(name).lower())
    if p is None:
        raise ValueError(f'неизвестный параметр {name!r}, допустимые: {", ".join(PARAMETERS)}')
    return p


def _as_list(v):
    if v is None:
        return None
    return v if isinstance(v, list) else [v]


def parse_vessel_list(items, n_links: int) -> set[int]:
    """[1, 5, "26-30", "100"] -> множество номеров сосудов."""
    out = set()
    for it in _as_list(items):
        s = str(it).replace(' ', '')
        if '-' in s.strip('-'):
            a, b = s.split('-', 1)
            out.update(range(int(a), int(b) + 1))
        else:
            out.add(int(s))
    bad = [v for v in out if not 1 <= v <= n_links]
    if bad:
        raise ValueError(f'нет сосудов с номерами {sorted(bad)[:10]} (в модели 1..{n_links})')
    return out


def select_vessels(net: Network, where) -> list[int]:
    """Номера сосудов (с 1), подходящих под условие where. Условия объединяются через И."""
    if where in (None, 'all', 'все'):
        return list(range(1, net.n_links + 1))
    if not isinstance(where, dict):
        raise ValueError(f'where должно быть all или словарём, получено {where!r}')
    known = {'vessels', 'id', 'type', 'kind', 'name', 'nodes'}
    extra = set(where) - known
    if extra:
        raise ValueError(f'неизвестные ключи в where: {sorted(extra)}; допустимые: {sorted(known - {"nodes"})}')
    sel = set(range(1, net.n_links + 1))
    if where.get('vessels') is not None:
        sel &= parse_vessel_list(where['vessels'], net.n_links)
    if where.get('id') is not None:
        ids = {int(x) for x in _as_list(where['id'])}
        sel = {j for j in sel if net.links[j - 1][ID] in ids}
    if where.get('type') is not None:
        types = {int(x) for x in _as_list(where['type'])}
        sel = {j for j in sel if net.links[j - 1][TYPE] in types}
    if where.get('kind') is not None:
        kinds = {'artery': 1, 'артерия': 1, 'vein': 2, 'вена': 2, 1: 1, 2: 2}
        want = {kinds[str(k).lower()] if str(k).lower() in kinds else int(k) for k in _as_list(where['kind'])}
        sel = {j for j in sel if net.links[j - 1][TYPEAV] in want}
    if where.get('name') is not None:
        words = [str(w).lower() for w in _as_list(where['name'])]
        sel = {j for j in sel if any(w in net.names[j - 1].lower() for w in words)}
    return sorted(sel)


def select_nodes(net: Network, where) -> list[int]:
    """Узлы-ткани (Type = 2) для Diff; where может содержать nodes: [номера узлов]."""
    tissue = [i for i, n in enumerate(net.nodes, 1) if n[0] == 2]
    if isinstance(where, dict) and where.get('nodes') is not None:
        want = parse_vessel_list(where['nodes'], len(net.nodes))
        tissue = [i for i in tissue if i in want]
    return tissue


def apply(net: Network, parameter: str, k: float, vessels: list[int], nodes: list[int] | None = None) -> int:
    """Умножить параметр на k на выбранных сосудах (или узлах для Diff). Возвращает число изменённых."""
    if parameter == 'Diff':
        for i in nodes or []:
            net.nodes[i - 1][NODE_DIFF] = f32(net.nodes[i - 1][NODE_DIFF] * k)
        return len(nodes or [])
    for j in vessels:
        l = net.links[j - 1]
        if parameter in FIELD:
            c = FIELD[parameter]
            l[c] = f32(l[c] * k)
        elif parameter in ('area', 'diameter'):
            m = k * k if parameter == 'diameter' else k
            for c in (SINIT, SMIN, SMAX):
                l[c] = f32(l[c] * m)
        elif parameter == 'compliance':
            s0 = l[SINIT]
            l[SMIN] = f32(s0 - (s0 - l[SMIN]) * k)
            l[SMAX] = f32(s0 + (l[SMAX] - s0) * k)
        else:
            raise ValueError(parameter)
    return len(vessels)


def check(net: Network) -> list[str]:
    """Проверка, что после изменений модель осмысленна."""
    problems = []
    for j, l in enumerate(net.links, 1):
        if not 0 < l[SMIN] <= l[SINIT] <= l[SMAX]:
            problems.append(f'сосуд {j}: нужно 0 < SMin <= SInit <= SMax, сейчас {l[SMIN]:.4g}, {l[SINIT]:.4g}, {l[SMAX]:.4g}')
        if not l[PMIN] < l[PMAX]:
            problems.append(f'сосуд {j}: нужно PMin < PMax, сейчас {l[PMIN]:.4g}, {l[PMAX]:.4g}')
        if not l[LENG] > 0:
            problems.append(f'сосуд {j}: длина должна быть > 0')
        if len(problems) > 5:
            break
    return problems
