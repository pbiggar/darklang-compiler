#!/usr/bin/env python3
"""Programs whose generated functions (ownership variants, closure specializations, literal clones,
accumulator helpers) are made in one compile."""
from pathlib import Path
import subprocess
import sys
import tempfile
import darkc_cache

# digits gets an ownership variant numbered past the symbols; the nested iter's
# known-closure helper used to take the same id, so main called the wrong function
PROGRAM = """let digits(n: Int64): List<Int64> = Stdlib.List.map(Stdlib.List.range(0, 53), fun i -> i / n)

let nestedReads(n: Int64): Int64 =
  let s = digits(n)
  [ [ 1, 2 ], [ 3 ] ] |> Stdlib.List.iter(fun runs -> runs |> Stdlib.List.iter(fun run -> Stdlib.printLine(Stdlib.Int64.toString(Stdlib.List.getAt(s, 30) |> Stdlib.Option.withDefault(-5)))))
  0

nestedReads(9)
"""

# sortBy's specialization is compiled apart from the expression, with an accumulator helper
# numbered after the program's functions; the literal clones of order and pad used to start
# from the same place, so a call meant for a clone ran the helper
EXPRESSION = """let order (query: String) (pairs: List<(String * String)>) : List<String> =
  Stdlib.List.map (Stdlib.List.sortBy pairs (fun pair -> let (left, right) = pair in right + left + query)) (fun pair -> let (_, right) = pair in right)

let pad (fill: String) (text: String) (width: Int64) : String =
  if Stdlib.String.length text >= width then text else pad fill (fill + text) width

let pairs = [("x", "b"), ("y", "a")] in
Stdlib.List.flatten
  [ order "b" pairs, order "c" pairs, order "d" pairs, order "e" pairs,
    [pad "-" "ab" 4L, pad "+" "ab" 5L, pad "*" "ab" 6L, pad "=" "ab" 7L] ]
"""


def main():
    compiler = Path(sys.argv[1]).resolve()
    with tempfile.TemporaryDirectory(prefix="dark-function-ids-") as temporary:
        directory = Path(temporary)
        source = directory / "program.dark"
        source.write_text(PROGRAM, encoding="utf-8")
        output = directory / "program"
        subprocess.run([str(compiler), *darkc_cache.flags(compiler), "-q", str(source), "-o", str(output)],
                       check=True, timeout=300)
        result = subprocess.run([str(output)], capture_output=True, text=True, timeout=10, check=False)
        assert (result.returncode, result.stdout) == (0, "3\n3\n3\n"), (result.returncode, result.stdout, result.stderr)
        subprocess.run([str(compiler), *darkc_cache.flags(compiler), "-q", "-e", EXPRESSION, "-o", str(output)],
                       check=True, timeout=300)
        result = subprocess.run([str(output)], capture_output=True, text=True, timeout=10, check=False)
        expected = '["a", "b", "a", "b", "a", "b", "a", "b", "--ab", "+++ab", "****ab", "=====ab"]\n'
        assert (result.returncode, result.stdout) == (0, expected), (result.returncode, result.stdout, result.stderr)
    print("Functions made during a compile keep distinct function ids")


if __name__ == "__main__":
    main()
