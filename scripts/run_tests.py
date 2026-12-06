#!/usr/bin/env python3
"""Run the Time Warp Classic test suite.

Usage:
    python3 scripts/run_tests.py            # whole suite
    python3 scripts/run_tests.py all -v     # same, verbose (used by the IDE)
    python3 scripts/run_tests.py gui        # one file/module filter

Run graphical and non-graphical tests in separate processes so Tk objects
are not collected by the web runner's background threads. Coverage is opt-in.
"""

import os
import subprocess
import tempfile
import sys
from pathlib import Path

PROJECT_ROOT = Path(__file__).resolve().parents[1]
TESTS_DIR = PROJECT_ROOT / "tests"


def main(argv):
    """Forward the arguments to pytest against the tests directory."""
    if not TESTS_DIR.is_dir():
        print(f"No test suite found at {TESTS_DIR}")
        return 1

    selectors = [arg for arg in argv if arg not in {"all", "tests"}]
    base = [
        sys.executable, "-m", "pytest", "-o", "addopts=",
        "-q", "--disable-warnings",
    ]
    files = sorted(TESTS_DIR.glob("test_*.py"))
    graphical = [
        path for path in files
        if path.name.startswith("test_gui_") or path.name == "test_syntax_highlighting.py"
    ]
    other = [path for path in files if path not in graphical]
    # Separate Tk and threaded web tests even when a -k filter is supplied.
    # Each process receives an isolated home; tests must not edit preferences.
    result = 0
    passed_group = False
    for group in (other, graphical):
        if not group:
            continue
        with tempfile.TemporaryDirectory(prefix="timewarp-tests-") as home:
            env = {**os.environ, "HOME": home, "USERPROFILE": home}
            command = [*base, *(str(path) for path in group), *selectors]
            print("Running:", " ".join(command), flush=True)
            code = subprocess.run(command, cwd=PROJECT_ROOT, env=env, check=False).returncode
            if code != 0 and code != 5:
                result = 1
            elif code == 0:
                passed_group = True
    return result if result else (0 if passed_group else 5)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
