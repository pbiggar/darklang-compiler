"""Runs the regression checks found by name, so adding one needs no dune edit.

`regressions.py DARK` runs every *_regression.py with the compiler, side by side.
`regressions.py --dune` prints a build and run rule for every *_regression.ml (see ml/dune).
Tests named in EXPLICIT take another executable and keep their own rule in dune."""
from concurrent.futures import ThreadPoolExecutor
import os
from pathlib import Path
import subprocess
import sys

HERE = Path(__file__).resolve().parent
EXPLICIT = {"differential_testing", "executable_path", "package_http", "package_probe", "stale_gap"}


def names(suffix):
    return sorted(n for p in HERE.glob("*_regression" + suffix)
                  if (n := p.name.removesuffix(suffix)).removesuffix("_regression") not in EXPLICIT)


def dune():
    for n in names(".ml"):
        print(f"(rule (copy# ../{n}.ml {n}.ml))\n"
              f"(executable (name {n}) (modules {n})\n"
              " (libraries dark_compiler tls-lwt x509 threads.posix)\n"
              " (flags (:standard -w @a -warn-error @a)))\n"
              f"(rule (alias runtest) (action (run %{{exe:{n}.exe}})))")


def run(compiler):
    def one(n):
        result = subprocess.run([sys.executable, str(HERE / (n + ".py")), compiler],
                                stdin=subprocess.DEVNULL, capture_output=True, text=True)
        return n, result.returncode, result.stdout + result.stderr

    with ThreadPoolExecutor(os.cpu_count()) as pool:
        failed = [(n, code, output) for n, code, output in pool.map(one, names(".py")) if code]
    for n, code, output in failed:
        print(f"== {n}.py failed (exit {code})\n{output}")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    dune() if sys.argv[1] == "--dune" else run(str(Path(sys.argv[1]).resolve()))
