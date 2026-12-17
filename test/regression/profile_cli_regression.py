#!/usr/bin/env python3
"""--profile DIR: the executable writes the file `dark profile` writes, a slice per read of stdin.
A build without it writes nothing."""
from pathlib import Path
import json
import platform
import subprocess
import sys
import tempfile
import darkc_cache

PROGRAM = """
let double(x: Int64): Int64 = x * 2

let echo(left: Int64): Int64 =
  if left == 0 then 0
  else
    let line = Stdlib.Cli.Stdin.readLine() in
    let _ = Stdlib.printLine(line + " " + Stdlib.Int64.toString(double(left))) in
    1 + echo(left - 1)

let run(): Int64 =
  let read = echo(3) in
  read + Stdlib.List.length(Stdlib.List.map([1, 2], fun x -> double(x)))

run()
"""


def main():
    if platform.system() != "Linux":
        print("--profile is Linux only; skipped on", platform.system())
        return
    compiler = str(Path(sys.argv[1]).resolve())
    with tempfile.TemporaryDirectory(prefix="profile-") as temporary:
        directory = Path(temporary)
        cache = darkc_cache.flags(compiler)
        (directory / "echo.dark").write_text(PROGRAM)
        profiles = directory / "out" / "profiles"
        plain, profiled = directory / "plain", directory / "profiled"
        for output, extra in ((plain, []), (profiled, ["--profile", str(profiles)])):
            result = subprocess.run([compiler, *cache, "-q", *extra, str(directory / "echo.dark"),
                                     "-o", str(output)], capture_output=True, text=True, timeout=300)
            assert result.returncode == 0, result.stdout + result.stderr

        ran = subprocess.run([str(plain)], input="one\ntwo\nthree\n", capture_output=True,
                             text=True, timeout=10)
        assert (ran.returncode, ran.stderr) == (0, ""), ran
        assert not profiles.exists(), "a build without --profile writes no profile"

        ran = subprocess.run([str(profiled), "a b"], input="one\ntwo\nthree\n",
                             capture_output=True, text=True, timeout=10)
        assert ran.returncode == 0, ran
        assert ran.stdout == "one 6\ntwo 4\nthree 2\n", ran.stdout
        files = list(profiles.glob("*.jsonl"))
        assert len(files) == 1, files
        assert ran.stderr == f"profile  {files[0]}\n", ran.stderr

        lines = [json.loads(line) for line in files[0].read_text().splitlines()]
        run, slices = lines[0], lines[1:]
        assert run["kind"] == "run" and run["build"] == "compiled", run
        assert run["command"] == f"{profiled} a b", run
        # the start, then one slice per line read
        assert [s["kind"] for s in slices] == ["slice"] * 4, slices
        assert [s["index"] for s in slices] == [0, 1, 2, 3], slices
        assert [s["input"] for s in slices] == ["", "line", "line", "line"], slices
        for s in slices:
            assert s["instructions"] == 0, s
            assert s["wallMs"] >= 0 and s["allocBytes"] >= 0, s
            assert s["frames"] >= s["packageCalls"] > 0 or s["index"] == 0, s
            assert sum(f["calls"] for f in s["fns"] if f["kind"] == "package") == s["packageCalls"], s
            assert sum(f["calls"] for f in s["fns"] if f["kind"] == "builtin") == s["builtinCalls"], s

        def calls(name):
            return [sum(f["calls"] for f in s["fns"] if f["fn"] == name) for s in slices]

        # a call counts where it returns, as in the interpreter
        assert calls("Darklang.Stdlib.Cli.Stdin.readLine") == [0, 1, 1, 1]
        assert calls("Darklang.Stdlib.printLine") == [0, 1, 1, 1]
        assert calls("echo") == [0, 0, 0, 4]
        assert calls("run") == [0, 0, 0, 1]
        assert any(s["allocBytes"] > 0 for s in slices), slices
        # a fn's time includes its callees
        last = {f["fn"]: f for f in slices[-1]["fns"]}
        assert last["run"]["ns"] >= last["Darklang.Stdlib.List.__map_i64_i64"]["ns"] > 0, last
    print("--profile writes a slice per line read, with calls and time per fn; a plain build writes none")


if __name__ == "__main__":
    main()
