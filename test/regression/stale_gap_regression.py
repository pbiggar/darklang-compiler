"""check_sources fails on a compiler-gap block whose declaration compiles now."""
import json
from pathlib import Path
import subprocess
import sys
import tempfile

SOURCE = """module Probe
// @compiler blocked: compiler-gap
let fixed (value: Bool) : Bool = value
// @compiler blocked: compiler-gap
let stillBroken (value: Bool) : Int64 = value
"""


def main():
    check = Path(sys.argv[1]).resolve()
    with tempfile.TemporaryDirectory(prefix="stale-gap-") as temporary:
        root = Path(temporary)
        for directory in ("porting", "upstream/packages"):
            (root / directory).mkdir(parents=True)
        (root / "porting/compiler-reasons.json").write_text(
            json.dumps({"compiler-gap": "Previously inspected limitation"}))
        (root / "porting/upstream-sources.list").write_text("packages/probe.dark\n")
        (root / "porting/upstream-annotations.tsv").write_text("")
        (root / "library-sources.list").write_text("")
        source = root / "upstream/packages/probe.dark"
        source.write_text(SOURCE)
        run = subprocess.run([str(check), str(root)], capture_output=True, text=True, timeout=60)
        assert run.returncode == 1, run
        assert run.stderr == ("Blocked as a compiler gap but compiles now; remove these rows and "
                              "run check_sources:\nProbe.fixed\n"), run.stderr
        source.write_text(SOURCE.replace("// @compiler blocked: compiler-gap\nlet fixed", "let fixed"))
        subprocess.run([str(check), str(root)], check=True, capture_output=True, timeout=60)
    print("check_sources flags a compiler-gap block that compiles now")


if __name__ == "__main__":
    main()
