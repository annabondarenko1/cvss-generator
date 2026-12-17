"""Чтение и проверка YAML-конфигурации серии (описание всех ключей в README)."""
from __future__ import annotations

from pathlib import Path

import yaml

from .variations import canon_parameter

ROOT = Path(__file__).resolve().parent.parent
METHODS = ('random', 'lhs', 'grid', 'one_at_a_time', 'table')

DEFAULT_SIM = {
    'start': 'continue',     # continue: продолжить сохранённое состояние модели, zero: начать с нуля
    'duration': 40.0,        # секунд модельного времени
    'dt': 0.02,              # шаг по времени
    'record_from': 0.0,      # с какой секунды (от старта) сохранять сигналы
    'record_every': 1,       # сохранять каждый n-й шаг
    'solver': 'original',    # original или cyclefix (см. README)
    'workers': 4,            # сколько моделей считать одновременно
}
DEFAULT_MEASURE = {'vessels': [1], 'point': 'middle'}


def resolve(path, base: Path | None = None) -> Path:
    """Путь из конфига: абсолютный, от текущей папки или от корня репозитория."""
    p = Path(path)
    if p.is_absolute():
        return p
    for b in (Path.cwd(), base, ROOT):
        if b is not None and (b / p).exists():
            return (b / p).resolve()
    return (ROOT / p).resolve()


def _variations(items, where_from: str) -> list[dict]:
    out = []
    for i, v in enumerate(items or [], 1):
        if not isinstance(v, dict):
            raise ValueError(f'{where_from}: вариация №{i} должна быть словарём')
        v = dict(v)
        if 'parameter' not in v and 'name' in v and 'filters' in v:
            v['parameter'] = v['name']   # старый формат generator.py
        if 'parameter' not in v:
            raise ValueError(f'{where_from}: у вариации №{i} нет ключа parameter')
        params = v['parameter'] if isinstance(v['parameter'], list) else [v['parameter']]
        v['parameter'] = [canon_parameter(p) for p in params]
        v.setdefault('name', '+'.join(v['parameter']))
        if 'filters' in v and 'where' not in v:   # старый формат: filters: {type, id, tag}
            f = {k: x for k, x in (v.pop('filters') or {}).items() if x not in (None, '-', '') and k != 'tag'}
            v['where'] = f or 'all'
        v.setdefault('where', 'all')
        out.append(v)
    return out


def load(path) -> dict:
    path = resolve(path)
    cfg = yaml.safe_load(Path(path).read_text(encoding='utf-8')) or {}
    if not isinstance(cfg, dict):
        raise ValueError('YAML должен быть словарём')
    cfg['_path'] = str(path)
    cfg.setdefault('name', Path(path).stem)
    cfg.setdefault('base_model', 'models/base_t10000.mdl')
    cfg.setdefault('seed', 42)

    s = cfg.get('sampling') or {}
    if 'mode' in cfg and not s:   # старый формат generator.py
        s = {'method': {'random_parameters': 'random', 'grid_cross': 'grid'}.get(cfg['mode'], cfg['mode']),
             'n': cfg.get('n_scripts')}
        cfg['variations'] = cfg.get('variations') or cfg.get('parameters')
    s.setdefault('method', 'random')
    if s['method'] not in METHODS:
        raise ValueError(f'sampling.method = {s["method"]!r}, допустимые: {", ".join(METHODS)}')
    s.setdefault('include_base', False)
    s.setdefault('test_fraction', 0.0)
    cfg['sampling'] = s

    cfg['variations'] = _variations(cfg.get('variations'), 'variations')
    groups = cfg.get('groups') or [{'name': 'all'}]
    norm = []
    for g in groups:
        g = dict(g)
        g.setdefault('name', f'group{len(norm) + 1}')
        g['variations'] = _variations(g.get('variations'), f'группа {g["name"]}')
        g.setdefault('n', s.get('n'))
        norm.append(g)
    names = [v['name'] for v in cfg['variations']]
    for g in norm:
        dup = set(names) & {v['name'] for v in g['variations']}
        own = [v['name'] for v in g['variations']]
        if dup or len(set(own)) != len(own):
            raise ValueError(f'имена вариаций должны различаться (группа {g["name"]}); задай name:')
    if len(set(names)) != len(names):
        raise ValueError('имена вариаций должны различаться; задай каждой name:')
    cfg['groups'] = norm

    m = {**DEFAULT_MEASURE, **(cfg.get('measure') or {})}
    if not isinstance(m['vessels'], list):
        m['vessels'] = [m['vessels']]
    cfg['measure'] = m
    sim = {**DEFAULT_SIM, **(cfg.get('simulation') or {})}
    if sim['start'] not in ('continue', 'zero'):
        raise ValueError('simulation.start: continue или zero')
    if sim['solver'] not in ('original', 'cyclefix'):
        raise ValueError('simulation.solver: original или cyclefix')
    cfg['simulation'] = sim
    cfg['output'] = str(resolve(cfg.get('output') or f'runs/{cfg["name"]}', ROOT))
    return cfg
