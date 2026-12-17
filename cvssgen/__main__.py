"""Командная строка: python -m cvssgen <команда> ...  (подробно в README)."""
from __future__ import annotations

import argparse
import sys
from pathlib import Path

from . import config


def main(argv=None):
    if hasattr(sys.stdout, 'reconfigure'):
        sys.stdout.reconfigure(encoding='utf-8', errors='replace')
    ap = argparse.ArgumentParser(prog='python -m cvssgen', description='Генерация серий моделей CVSS')
    sub = ap.add_subparsers(dest='cmd', required=True)

    p = sub.add_parser('vessels', help='список сосудов модели, поиск по названию / ID')
    p.add_argument('--model', default='models/base_t10000.mdl')
    p.add_argument('--find', help='часть названия, например "бедрен" или "femoral"')
    p.add_argument('--id', type=int, help='показать сосуды с этим ID')
    p.add_argument('--export', help='сохранить полный список в CSV')

    p = sub.add_parser('plan', help='только составить план (plan.csv, operations.csv), без расчёта')
    p.add_argument('config')
    p.add_argument('--sites', help='сосуды измерения через запятую, вместо measure.vessels')
    p.add_argument('--force', action='store_true')

    p = sub.add_parser('run', help='составить план и посчитать модели (готовые пропускаются)')
    p.add_argument('config')
    p.add_argument('--sites', help='сосуды измерения через запятую, вместо measure.vessels')
    p.add_argument('--workers', type=int, help='сколько моделей считать одновременно')
    p.add_argument('--limit', type=int, help='посчитать только первые N (для пробы)')
    p.add_argument('--retry-failed', action='store_true', help='пересчитать модели с ошибкой')
    p.add_argument('--force', action='store_true', help='перезаписать серию с тем же name')

    p = sub.add_parser('status', help='сколько моделей посчитано')
    p.add_argument('run')

    p = sub.add_parser('collect', help='собрать dataset.npz и summary.csv')
    p.add_argument('run')
    p.add_argument('--window', type=float, default=0.8, help='секунд в конце для показателей (по умолчанию 0.8 = один удар)')

    p = sub.add_parser('plot', help='графики сигнала во всех моделях')
    p.add_argument('run')
    p.add_argument('--signal', default='P', choices=['P', 'Q', 'U', 'S'])
    p.add_argument('--vessels', help='только эти сосуды, через запятую')
    p.add_argument('--seconds', type=float, default=3.0, help='последние N секунд')

    p = sub.add_parser('scenario', help='экспорт плана в текстовый сценарий клонирования CVSSCtrl')
    p.add_argument('config')
    p.add_argument('-o', '--output', default='scenario.txt')

    a = ap.parse_args(argv)
    try:
        if a.cmd == 'vessels':
            from .model import read_mdl, write_vessels_csv
            net = read_mdl(config.resolve(a.model))
            if a.export:
                write_vessels_csv(net, Path(a.export))
                print(f'{a.export}: {net.n_links} сосудов')
                return
            rows = net.vessel_table()
            if a.find:
                rows = [r for r in rows if a.find.lower() in r['name'].lower()]
            if a.id is not None:
                rows = [r for r in rows if r['id'] == a.id]
            print(f'{"№":>5} {"ID":>5} {"Type":>5} {"вид":6} {"Leng":>8} {"SInit":>8}  название')
            for r in rows:
                print(f'{r["vessel"]:>5} {r["id"]:>5} {r["type"]:>5} {r["kind"]:6} {r["leng"]:>8.3f} {r["sinit"]:>8.4f}  {r["name"]}')
            print(f'всего: {len(rows)}')
        elif a.cmd in ('plan', 'run', 'scenario'):
            from .runner import Series
            cfg = config.load(a.config)
            s = Series(cfg, getattr(a, 'sites', None))
            if a.cmd == 'scenario':
                from .scenario import export
                export(s, Path(a.output))
            elif a.cmd == 'plan':
                problems = s.write_plan(a.force)
                print(f'План: {len(s.plan)} моделей -> {s.out / "plan.csv"}, {s.out / "operations.csv"}')
                print('Сосуды измерения:', ', '.join(f'{v}(т.{p})' for v, p in s.sites))
                if problems:
                    print('Некорректные модели:', {k: v[0] for k, v in list(problems.items())[:10]})
            else:
                s.run(a.workers, a.limit, a.retry_failed, a.force)
        elif a.cmd == 'status':
            from collections import Counter
            from .collect import status
            st = status(Path(a.run))
            print(dict(Counter(r['status'] for r in st)))
            for r in st:
                if r['status'] == 'failed':
                    print(f'  {r["id"]}: {r["reason"]}')
        elif a.cmd == 'collect':
            from .collect import collect
            collect(Path(a.run), a.window)
        elif a.cmd == 'plot':
            from .plots import plot
            plot(Path(a.run), a.signal, a.vessels, a.seconds)
    except (ValueError, FileNotFoundError, KeyError) as e:
        raise SystemExit(f'Ошибка: {e}')


if __name__ == '__main__':
    main()
