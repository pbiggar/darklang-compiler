#!/usr/bin/env python3
"""Check that --builtins lists power from the selected upstream Power trait."""

import json
from pathlib import Path
import subprocess
import sys


def main():
    compiler = Path(sys.argv[1]).resolve()
    result = subprocess.run(
        [str(compiler), "--builtins", "--json"],
        capture_output=True, text=True, timeout=180, check=True,
    )
    assert "power" in json.loads(result.stdout), "--builtins omitted power"
    print("The builtin catalog includes power from the selected trait")


if __name__ == "__main__":
    main()
