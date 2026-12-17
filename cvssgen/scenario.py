"""Экспорт плана в текстовый сценарий клонирования CVSSCtrl (раздел 14 руководства).

Нужен, если хочется сделать клоны .mdl в оболочке CVSSCtrl, а не считать здесь.
Оболочка умеет только умножать SInit, SMin, SMax, PMin, PMax, Leng, Diff
на всех сосудах или с фильтром по одному Type / ID, поэтому:
  area и diameter превращаются в три операции SInit, SMin, SMax;
  compliance и выбор сосудов по номеру или названию в сценарий не переводятся.
"""
from __future__ import annotations

from pathlib import Path


def _filters(where):
    if where in (None, 'all', 'все'):
        return [('-', '-')]
    extra = set(where) - {'type', 'id'}
    if extra:
        raise ValueError(f'сценарий CVSSCtrl не умеет условие {sorted(extra)}; можно только type и id')
    types = where.get('type', ['-'])
    ids = where.get('id', ['-'])
    types = types if isinstance(types, list) else [types]
    ids = ids if isinstance(ids, list) else [ids]
    return [(str(t), str(i)) for t in types for i in ids]


def export(series, path: Path) -> None:
    scripts = []
    for row in series.plan:
        ops = []
        for v in series.variations_for(row):
            k = float(row[v['name']])
            for p in v['parameter']:
                if p == 'compliance':
                    raise ValueError('compliance нельзя выразить сценарием CVSSCtrl')
                names = ['SInit', 'SMin', 'SMax'] if p in ('area', 'diameter') else [p]
                m = k * k if p == 'diameter' else k
                for t, i in _filters(v['where']):
                    ops += [f'{n}  {m:.10g}  {t}  {i}  -' for n in names]
        scripts.append(ops)
    lines = ['# Number of scripts', str(len(scripts))]
    for ops in scripts:
        lines += ['# script', '# Number of operations in script', str(len(ops)),
                  '# Operations: Parameter  Mul  Type  ID  Tag', *ops]
    Path(path).write_text('\n'.join(lines) + '\n', encoding='ascii')
    print(f'{path}: {len(scripts)} скриптов. Клон N соответствует строке плана с тем же порядковым номером.')
