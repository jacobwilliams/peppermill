"""Run fpm for peppermill with the settings Qt needs.

qt-fortran's helper (tools/fpm_qt.py in the qt-fortran package) supplies the
C++ compiler, Qt's include paths and the linker settings to fpm. fpm puts that
package in build/dependencies/ when it fetches the dependencies, so this
script fetches them first (`fpm update`) if they are not there yet, then
hands every argument to the helper:

    python tools/fpm_qt.py build --profile debug
    python tools/fpm_qt.py run peppermill -- de440s.bsp
    python tools/fpm_qt.py --env      # export lines for plain `fpm` in this shell
"""

import os
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
HELPER = os.path.join(ROOT, "build", "dependencies", "qt-fortran", "tools", "fpm_qt.py")


def main():
    os.chdir(ROOT)
    if not os.path.isfile(HELPER):
        print("fpm_qt: fetching the dependencies (fpm update)", file=sys.stderr)
        subprocess.check_call(["fpm", "update"])
    if not os.path.isfile(HELPER):
        sys.exit(f"fpm_qt: {HELPER} not found after `fpm update`")
    sys.exit(subprocess.call([sys.executable, HELPER, *sys.argv[1:]]))


if __name__ == "__main__":
    main()
