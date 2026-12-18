# Stream parity contract

Semantic comparison baseline: `darklang/dark@04fbe9dcc995c6188757d583e273cbd30a3e2d3d`.
The [source ledger](../../porting/README.md) owns current support and test dispositions.

Interpreter anchors are `packages/darklang/stdlib/stream.dark`,
`backend/src/Builtins/Builtins.Pure/Libs/Stream.fs`,
`backend/src/LibExecution/RuntimeTypes.fs`,
`backend/src/LibExecution/Stream.fs`, and
`backend/tests/Tests/Stream.Tests.fs` at the pinned revision. Compiler anchors
are `packages/darklang/stdlib/stream.dark`, `src/AST.ml`,
`src/frontend/WrittenChecking.ml`,
`src/passes/anf/RefCountInsertion.ml`, and both
`src/backend/arm64/Backend_Arm64_CodeGen.ml` and `src/backend/x64/CodeGen_X86_64.ml`.

## Public operations

| Operation | Contract | Compiler source/test anchor |
|---|---|---|
| `fromList : List<'a> -> Stream<'a>` | Lazy list producer; source ownership moves into producer state. | `Stream.dark:fromList`; `e2e/upstream/stdlib/stream.dark` |
| `unfold : 's * ('s -> Option<('a * 's)>) -> Stream<'a>` | Does not call `step` until pulled; each `Some` replaces the hidden state. | `Stream.dark:unfold`; `e2e/stream.e2e` |
| `next : Stream<'a> -> Option<('a * Stream<'a>)>` | The head and the rest. The answer is kept, so reading again gives the same; reading never changes the stream. | `Stream.dark:next`; both Stream E2E files |
| `toList : Stream<'a> -> List<'a>` | Tail-recursively reads every element. A second read gives the same list. | `Stream.dark:toList`; both public Stream corpora |
| `toBlob : Stream<UInt8> -> Blob` | Drains through `Blob.fromList`. | `Stream.dark:toBlob`; upstream Stream corpus |
| `close : Stream<'a> -> Unit` | Idempotent. It disposes hidden state once and makes future pulls empty. | `Stream.dark:close`; internal lifecycle corpus |
| `map` | Lazy, order-preserving transformation; closing it closes the source. | `Stream.dark:map`; both Stream corpora |
| `filter` | Pulls only as needed to find the next accepted value; closing it closes the source. | `Stream.dark:filter`; both Stream corpora |
| `take` | Lazy bounded view; zero/negative counts pull nothing; the source stays as it was. | `Stream.dark:take`; both Stream corpora |
| `concat` | Reads sources in order; closing it closes every source. | `Stream.dark:concat`; both Stream corpora |

The portable combinators are Dark source, matching the interpreter's public
algorithm where its representation permits. Typed raw-slot construction,
state advancement, close, and backend finalization are compiler internals.

## Opaque type and value behavior

`Stream<'a>` is a built-in opaque type with no constructors or patterns. It is
propagated through the canonical parser, aliases, substitution, unification,
specialization/mangling, inference, IR type traversals, and value rendering.
Two values compare equal only when they are the same handle. Ordering is
rejected by AOT type checking. Rendering produces `<stream>` without pulling.
Streams have no persistence encoding and therefore cannot be serialized as
program data. These checks live in `e2e/stream.e2e`.

The interpreter performs unsupported-operation and some callback checks while
executing. The compiler intentionally rejects statically knowable invalid
operations, such as Stream ordering, during AOT type checking; the earlier
error phase is a compiler-model divergence, not an alternate runtime result.

## Native handle ABI

The opaque pointer addresses a 32-byte owned root:

| Offset | Field |
|---:|---|
| 0 | lifecycle tag |
| 8 | owned `Unit -> Option<'a>` step closure |
| 16 | owned `Unit -> Unit` disposer closure |
| 24 | reference count |

Producer state is erased behind a typed owned raw cell captured by both
closures. Replacing or disposing that cell uses typed `RawTake`, so managed
state is released exactly once. `RcShape.StreamRoot`/`RcKind.StreamHeap`
preserve the handle through aliases and containers. On the last release both
backends run the same idempotent close boundary, release callback captures,
return fixed-size storage to free lists, and balance leak accounting.

## Values over sources

Every stream a program sees is a value handle (lifecycle tag 6). Its step slot
answers a typed owned cell holding `(read, kept)`: `read false` produces the
first element and the rest as a new value, `read true` closes the source, and
`kept` holds the first answer once read. Its close slot disposes the cell, so
releasing one value never closes a source another value still reads. A native
source (`__new`, `__fromProducer`, `unfoldWithRelease`) is a raw handle behind
a value, with the lifecycle below; it closes when exhausted, explicitly closed,
or when the last value reading it is released. darkc's own one-pass readers use
`Stdlib.Stream.__pull`, which on a value moves that value on to its rest.

## Lifecycle transitions

| Current state | Event | Next state and effect |
|---|---|---|
| ready | `next` | advancing, invoke one step |
| ready | `close`/last release | closed, invoke disposer once |
| advancing | callback yields `Some` | ready, publish one value |
| advancing | callback yields `None` | exhausted then closed, dispose once |
| advancing | `close` | close-requested; callback completion closes and publishes no value |
| advancing/close-requested | overlapping `next` | stable runtime error |
| close-requested | callback completes | closed, dispose once |
| exhausted/failed | close/last release | closed, dispose once |
| closed | `next`/`close`/last release | no-op (`next` returns `None`) |

The typed cases are encoded by private lifecycle tags because the public ABI
is an opaque native block. No public program can observe or construct a tag.
`e2e/stdlib-internal/stream.e2e` observes disposer counts rather than only
materialized values, covering natural and empty exhaustion, repeated close,
abandonment, early take, concat handoff, and nested transformations.

Callback runtime errors retain their existing message and exit behavior. Since
the native executable's language-visible runtime-error path terminates the
process, process teardown is the outermost resource boundary; normal return,
early termination, explicit close, exhaustion, and abandonment use synchronous
in-process disposal.

## Classified differences

- **Compiler extension:** last-owner release deterministically closes an
  abandoned Stream's source. The interpreter relies on GC finalization.
- **Intentional AOT divergence:** statically invalid Stream operations fail at
  compilation rather than after evaluation begins.
- **Behavior-neutral omission:** the interpreter has a chunked byte-reading
  fast path. The compiler implements `toBlob` by draining `UInt8` values through
  the existing Blob constructor; performance is out of scope and observable
  values, pull boundaries, and close behavior are unchanged.
- **No compiler-only public Stream operations:** the public API is the ten
  operations in the table. Names beginning `__` are private lowering support.
