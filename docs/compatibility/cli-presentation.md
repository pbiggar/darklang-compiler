# CLI presentation parity

Semantic comparison baseline: `darklang/dark@04fbe9dcc995c6188757d583e273cbd30a3e2d3d`.
The [source ledger](../porting/README.md) owns current support and test dispositions.

The pinned interpreter sources are
`packages/darklang/stdlib/cli/log.dark` and
`packages/darklang/stdlib/cli/ui/{color,progress,prompt,spinner,table}.dark`.
The runtime primitives are in
`backend/src/Builtins/Builtins.Cli/Libs/Output.fs:18-50` and
`Stdin.fs:394-408`. The starting compiler revision had no corresponding
modules. They are implemented in current main; the initial absence was a
closed implementation gap, not an intentional divergence.

## Presentation contract

All control bytes are unconditional. Redirection does not remove ANSI escapes
or carriage returns, and there is no `isatty` branch, animation timer,
alternate screen, cursor cleanup, or terminal-width calculation.

| Surface | Destination and exact byte shape | Newline | Return and input behavior | Classification |
| --- | --- | --- | --- | --- |
| `Builtin.print(String): Unit` | stdout; input UTF-8 bytes unchanged | none | `Unit`; ordered effect | Shared |
| `Builtin.printLine(String): Unit` | stdout; input UTF-8 bytes followed by `0a` | exactly one LF | `Unit`; ordered effect | Shared |
| `Stdlib.print(String): Unit` | forwards the supplied UTF-8 bytes to `Builtin.print` | none | `Unit`; ordered effect | Shared |
| `Stdlib.printLine(String): Unit` | forwards the supplied UTF-8 bytes to `Builtin.printLine` | exactly one LF | `Unit`; ordered effect | Shared |
| `Stdlib.printLines(List<String>): Unit` | invokes `Stdlib.printLine` once per element, head to tail | one LF per element | empty list has no effect; `Unit` | Shared |
| `Builtin.stdinReadLine(Unit): String` | reads fd 0; accepts LF, CRLF or CR and omits the terminator | none added | preserves unread bytes, returns a partial final line, and returns `""` at immediate EOF | Shared |
| `Builtin.stdinReadAll(Unit): String` | shared stdin reader, UTF-8 decoding | preserves all newlines | reads to EOF, preserving buffered input | Shared |
| `Builtin.stdinReadExactly(Int): String` | shared reader, UTF-16 unit count | preserves newlines | short result at EOF; invalid counts fail; split surrogates render as replacement | Shared |
| `Builtin.stdinReadKey(Unit): KeyRead` | native terminal events; direct syscalls | no input echo | redirected input yields Escape; terminal state is restored | Shared |
| `Builtin.stdinReadInput(Int64): Blob` | raw terminal bytes, one read; direct syscalls | no input echo | redirected input yields Escape when unbounded, empty when bounded; terminal state is restored | Shared |
| `Builtin.syscallPoll(List<(Int * Int64)>, Int64): Result<Blob, Int64>` | waits for one of the descriptors' poll events; the pollfd records, revents at byte 6 | none | revents all zero on timeout; an unbounded wait on a raw terminal ends with errno 4 on resize | Shared |
| `Builtin.ioTerminalMode(Int64, Bool, Option<Blob>): Result<Unit, Int64>` | raw: no echo, line editing, signal keys or flow control, VMIN 1; off restores the saved flags. `Some` bytes replace what is written to the descriptor when the program ends (empty for nothing); `None` keeps them | none | when the program ends (an exit, a runtime error, SIGINT or SIGTERM), the exit bytes are written and the saved mode put back; ENOTTY when not a terminal; E2BIG past 512 exit bytes; SIGWINCH is held while raw | Shared |
| `Builtin.consoleWrite(Int64, Blob, Bool): Result<Unit, Int64>` | the bytes to stdout (1) or stderr (2), written in full; SGR sequences go as the stream's text would unless the flag keeps every byte | none | `Error 9` for any other stream | Shared |
| `UI.Color.esc(String, String): String` | `1b 5b`, code, `6d`, text, `1b 5b 30 6d` | none | wraps empty text too; an inner reset remains observable | Shared |
| Color helpers | `red=31`, `green=32`, `yellow=33`, `blue=34`, `magenta=35`, `cyan=36`, `white=37`, `gray=90`, `bold=1`, `dim=2`, `italic=3`, `underline=4`, `strikethrough=9`, `bgRed=41`, `bgGreen=42`, `bgYellow=43`, `bgBlue=44` | none | return the wrapped string | Shared |
| `Log.info/warn/error/debug/success(String): Unit` | stdout only; colored `[INFO]`, `[WARN]`, `[ERROR]`, `[DEBUG]`, or `[OK]`, one space, then the original message | exactly one LF | `Unit`; stderr is untouched | Shared |
| `UI.Progress.bar(Int, Int, String): Unit` | stdout; CR, `[`, `#` fill, `-` fill, `] `, truncated percentage, `% `, label; width is 30 | LF only when `current >= total` | `Unit`; total zero produces zero fill and zero percent; out-of-range arithmetic is not clamped | Shared |
| `UI.Prompt.ask(String): String` | stdout prompt is `question + " "` and is visible before the read | no prompt LF | returns the line; EOF returns `""` | Shared |
| `UI.Prompt.confirm(String): Bool` | stdout prompt is `question + " [y/N] "` | no prompt LF | only case-insensitive `y` or `yes` is true; EOF is false | Shared |
| `UI.Prompt.select(String, List<String>): String` | stdout question plus LF, bold one-based choices plus LF, then `Enter number: ` | retries add exactly one colored error line | surrounding whitespace and leading `+` follow pinned `Int.parse`; invalid numbers use `Please enter a number`, invalid indices use `Invalid selection`; EOF remains the pinned retry loop | Shared |
| `UI.Spinner.run<a>(String, Unit -> a): a` | stdout `message + "... "`, then the function, then green `done` | completion has exactly one LF | invokes once and returns the untouched result; failure or signal emits no fabricated completion | Shared |
| `UI.Table.print(List<String>, List<List<String>>): Unit` | stdout bold header, hyphen separator, and rows; two spaces separate columns | one LF per emitted line | widths are maximum EGC counts; cells are right-padded, short rows use empty cells, surplus cells are ignored | Shared |
| Final `Unit` | no automatic bytes | none | explicit effects remain visible; non-Unit results retain normal rendering | Shared |

The public prelude accepts only String (or List<String>). It never renders an
arbitrary value. Implicit final-result rendering is a separate compiler-driver
stage: non-Unit final results use their typed renderer, while a final Unit is
suppressed. Explicit output bytes are not re-rendered or followed by implicit
Unit text.

Writes use fd 1 and reads use fd 0. Native writes retry `EINTR` and continue
after partial writes. Text reads decode UTF-8 with replacement for malformed input, retain bytes after a
terminator for the next call, and deterministically map EOF to the behaviors in
the table. Default OS signal termination is retained: bytes already written
remain observable, while no synthetic completion or cleanup sequence is added.

## Intentional phase and syntax differences

The compiler still rejects statically invalid programs during AOT type
checking even where the interpreter would reach an equivalent error during
evaluation. That timing is the intentional phase difference; presentation
functions do not add runtime type dispatch to imitate it.

## Native implementation anchors

The typed intrinsic registry is
`src/DarkStdlib.ml`. Effect nodes begin at
the ANF, MIR, and LIR definitions; intrinsic lowering lives in
`src/passes/anf/lowering/LoweringPrimitives.ml`. Both native implementations are under
`backend/{arm64,x64}/instructions/`. They are separate from the final-result
print instructions and participate in optimization, liveness, allocation, and
IR printing as ordered effects.

The root presentation source is `packages/darklang/stdlib/__print.dark`, loaded immediately
after List by `src/driver/StdlibCompilation.ml`. Its `printLines` composition uses
the portable ordered recursion at `packages/darklang/stdlib/list.dark`; no native list
traversal was added. The package load order is recorded in `src/CompilerLibrary.ml` and the
adapted sources are `packages/darklang/stdlib/cli/ui/Color.dark`, `packages/darklang/stdlib/cli/log.dark`, and the
`Progress.dark`, `Prompt.dark`, `Spinner.dark`, and `Table.dark` files in
`packages/darklang/stdlib/cli/ui/`. EGC measurement is
routed through `packages/darklang/stdlib/string.dark`; signed selection parsing is aligned at
`packages/darklang/stdlib/int.dark`. Unit suppression is in
`src/passes/anf/PrintInsertion.ml`, and CLI execution is coordinated by
`src/driver/CompilerExecution.ml` and `src/Program.ml`.

## Focused probes

The executable matrix is
`test/fixtures/e2e/interpreter/cli_presentation.e2e`. Public prelude probes at
lines 9-20 cover empty and Unicode strings, embedded/trailing newlines, empty
and multi-element lists, mixed ordered writes, optimized and unoptimized
execution, zero stderr, and final Unit suppression. The fixture uses the explicit
closed-or-bytes stdin model and exact-byte output mode defined in
`test/test-suite-tooling/TestDSL/E2EFormat.ml:18-27`; comparison occurs without trimming in
`test/test-suite-tooling/Runners/E2ETestRunner.ml:992-1004`. The 18 pinned upstream color cases are
enabled at `test/test-suite-tooling/TestRunner.ml:493`.

Redirected prompt and interrupted-spinner probes check exact bytes, empty stderr
and native SIGINT termination. An interrupted spinner must not print `done`;
this exercises the OS signal boundary rather than interpreter cleanup.
