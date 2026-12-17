"""Сборка решателя из исходников solver/src в solver/bin.

Нужна, только если хочешь пересобрать решатель сам: готовые .exe уже лежат в solver/bin.
Требуется Intel Visual Fortran (проверено на Intel Composer XE 2015, 32 бита).

    python solver/build.py
    python solver/build.py --ifortvars "D:/Intel/bin/ifortvars.bat"

Собираются два варианта:
  cvss_run.exe          исходное ядро CVSS без изменений;
  cvss_run_cyclefix.exe  то же, но с экспериментальной правкой строки 92 videocu12.for
                        (проверка Vmax только в фазе наполнения, см. README).
"""
import argparse
import shutil
import subprocess
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
SRC, BIN = HERE / 'src', HERE / 'bin'
DEFAULT = r'C:\Program Files (x86)\Intel\Composer XE 2015\bin\ifortvars.bat'
OPT = '/nowarn /O2 /Qipo /Qprec-div- /fp:fast=2 /align:dcommons /assume:buffered_io /MT'
CORE = 'core.for StatFlux.for STEP9.FOR STEP_CON.FOR vidstep12.for SYA12.FOR'
BEFORE = b'if(v_heart.ge.v_max) t_dias_t=t_cur'
AFTER = b'if(isys.eq.0.and.v_heart.ge.v_max) t_dias_t=t_cur'


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--ifortvars', default=DEFAULT)
    a = ap.parse_args()
    BIN.mkdir(exist_ok=True)
    # Intel Fortran не любит кириллицу в путях, поэтому собираем во временной папке.
    with tempfile.TemporaryDirectory(prefix='cvss_build_') as tmp:
        b = Path(tmp)
        for f in SRC.iterdir():
            shutil.copyfile(f, b / f.name)
        main_for = (b / 'CVSSMain.for').read_bytes()
        (b / 'core.for').write_bytes(b''.join(l for l in main_for.splitlines(True) if not l.startswith(b'!DEC$')))
        cyc = (b / 'videocu12.for').read_bytes()
        assert cyc.count(BEFORE) == 1, 'не найдена строка для правки в videocu12.for'
        (b / 'cycle.for').write_bytes(cyc.replace(BEFORE, AFTER))
        for exe, heart in (('cvss_run.exe', 'videocu12.for'), ('cvss_run_cyclefix.exe', 'cycle.for')):
            cmd = f'call "{a.ifortvars}" ia32 >nul && ifort {OPT} /exe:{exe} cvss_run.for {CORE} {heart}'
            r = subprocess.run(cmd, shell=True, cwd=b, capture_output=True, text=True, errors='replace')
            if r.returncode or not (b / exe).exists():
                print(r.stdout[-3000:], r.stderr[-3000:])
                raise SystemExit(f'Сборка {exe} не удалась')
            shutil.copyfile(b / exe, BIN / exe)
            print('собран', BIN / exe)


if __name__ == '__main__':
    main()
