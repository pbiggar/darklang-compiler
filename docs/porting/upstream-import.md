# Importing the pinned upstream corpus

The import uses a direct inventory of upstream source items.
Parsing and inventory discovery do not require type checking or executing their
bodies. The source pin remains in `porting/sources.yaml`.

After `./build --ai`, check the entire pinned Dark source corpus with:

```bash
python3 scripts/check-upstream-parsing.py --upstream /path/to/interpreter
```

This reads committed blobs at the pin, including all `.dark` files under
`packages/` and `backend/testfiles/execution/`. It ignores dirty and untracked
checkout files. The report under `TestResults/porting/` accounts for every
selected file and lists its parsed declarations and tests. Types, functions,
`val`s, traits, implementations and their members are included; a named test
containing multiple assertions is still one test. Interpreter host tests written
in F# are outside this Dark source import.

## Per-item compiler annotations

`upstream/` holds the pinned files unchanged. Compiler dispositions are rows of
`porting/upstream-annotations.tsv`: the path below `upstream/`, the qualified
item name and the disposition, separated by tabs. There are no file-level
annotations. No row means the item is selected normally, not that an execution
has passed.

```text
packages/darklang/tests/x.dark	Darklang.Tests.X.evaluatesOnce	blocked: test-counter
packages/darklang/x.dark	Darklang.X.localDb	blocked: upstream-dependency diagnostic="Unknown function or value 'Stdlib.LocalStore.path'"
packages/darklang/x.dark	Darklang.X.inspect	excluded: runtime-reflection
packages/darklang/stdlib/base64.dark	Darklang.Stdlib.Base64.decode	replace: packages/darklang/stdlib/base64.dark#Darklang.Stdlib.Base64.decode reason=interpreter-intrinsic
```

Reasons are short tags defined in `porting/compiler-reasons.json`. Loading
rejects unknown tags, two rows for one item, and rows naming an item the file
does not have. Compiler test fixtures outside `upstream/` keep the same
dispositions as `// @compiler` line comments before the item.
Blocked items may carry a nonempty JSON-quoted `diagnostic=` field recording
the observed compiler error. It is investigation evidence, not an executed
expected-failure contract. The native inventory preserves it. Use this to name
the actual unavailable dependency or compiler limitation rather than treating
an imported implementation as absent.
Expected failures (`xfail`) exist only as `// @compiler` comments in compiler
fixtures; imported tests take no xfail rows (see below). They require a nonempty
diagnostic matcher and a compile/runtime phase, plus exactly one
`class=aot-rejection`, `class=missing-support` or `class=upstream-bug` field
before `reason=TAG`. An AOT classification with a runtime phase is invalid.
Replacement targets are repository-relative
`path#declaration` references and require a reason.

The fixture runner reads these annotations in both execution tests and named
package tests. Blocked and excluded tests remain discovered and are skipped
before preamble compilation. Every other imported test runs; its result (pass,
fail, or skip with its reason) goes to `TestResults/upstream-tests.json`, and a
failing imported test doesn't fail the run. On a PR, CI fails only for imported
tests that passed on main (`scripts/upstream-test-gate`).

For an accepted diagnostic difference, use a per-test annotation such as
`error-message compile: "Cannot parse JSON into function type" reason=diagnostic-difference`.
Use `runtime:` when rejection depends on the value. The upstream test must
already expect an error. These are runnable negative tests, not expected
failures: compilation or execution must fail in the annotated phase with the
compiler diagnostic. Wrong phases, unrelated messages, successful execution,
signals and runtime leaks fail the test. The original upstream expectation
remains unchanged. The ledger records these tests as `run`, with the override
and its reason available in the native inventory.

## Selecting declarations

`SourceSelection.select` receives parsed source files, root paths and a contract
context. It discards blocked/excluded bodies and resolves replacement targets
before body checking. Targets must preserve the original public identity and
provide a concrete implementation of the same declaration kind. Missing,
ambiguous and duplicate definitions are errors. Compiler-only `__` helpers in
replacement files are included without implicitly importing public siblings.

Function contracts compare resolved argument and return types, generic arity,
bounds and declared effect rows. Generic binder names can differ. Type
replacements preserve public record fields, enum cases and payloads, aliases
and bounds. `val`s have no declared type: their original initializer must have
a type the checker can establish in the supplied context. An unsupported
intrinsic initializer cannot be accepted by assuming its replacement's type.

Unavailable declarations retain their names and reason tags in the selection.
An unavailable trait/implementation member makes its container unavailable;
it never leaves a partially implemented container. Member and whole-container
replacements are not enabled yet; the supported replacement kinds are
functions, types and `val`s.

The complete corpus is imported under `upstream/` and embedded alongside the
compiler implementation sources. Root declarations select their replacements;
explicit compiler supplements retain APIs and helpers that are outside the
pinned interpreter contract. Compiler replacements preserve the source order of
those implementation files so constants remain available to their callers.
An explicit exclusion suppresses matching declarations in compiler supplements
as well, so an excluded API cannot become callable through that layer.

`probe_helpers --packages ROOT MANIFEST REPORT` probes blocked package
functions, types and values against the selected library. It checks candidate
types together so mutually recursive types can become available, retries other
candidates as dependencies become available and checks the accepted declarations together,
removing attributable combined failures and retrying their dependents. This is
a type-checking probe; promoting declarations still requires checking the real
source selection, native compilation and the test suite. The default invocation
without `--packages` retains the test-helper probe.
`--all-blocked` inspects every blocked declaration reason and includes traits
and implementations. Its report records source checking only; a checked row
does not authorize promoting a known native compilation or execution failure.

`check_sources --native ROOT` runs the selected on-disk declarations through
the host native library pipeline, including specialization and allocation,
both with and without imported test helpers. It also compiles a trivial caller
against each library to check that its context can be reused.
This catches failures that source checking alone cannot establish. Run it before
embedding a newly enabled batch, then rebuild and run the complete host suite.
Executable script bodies remain blocked with `script-entrypoint`: importing a
script does not make its entry expressions reusable library declarations.

Both execution assertions and named tests are discovered from the parsed AST.
Documentation examples in string literals are never tests. A named test is
wrapped only for execution; its body and expected error remain unchanged. A
failed named assertion reports its upstream failure messages before returning a
failed comparison. The imported `Stdlib.Test` package supplies assertion values
and aggregation; the compiler replacements for value-rendering diagnostics are
marked explicitly with `test-diagnostics`.

The ledger now reads these sources directly. It has no per-item YAML test or
declaration mapping and no central exclusion table. Its readiness check rejects
pending test classifications. Compilation and execution receipts remain separate
from the source dispositions.

Application compilation selects upstream library packages. The runner builds a
separate imported-test library that also includes the selected original test
helpers, types and values. Each imported test uses that library context. This
keeps unrelated test constructors and helper functions out of application scope;
all imported tests remain discovered and controlled by their own annotations.
