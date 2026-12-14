# Tail-Call Optimization

Tail-call optimization replaces a call in return position with a jump, keeping
stack use constant. Completion-sensitive interpreter compatibility and
recursive ownership are recorded in the
[recursion compatibility ledger](../../compatibility/language/recursion.md).

## Detection

Production pass `src/passes/anf/SSATailCallDetection.ml` recognizes calls whose
result is returned without further computation in high-level SSA blocks. It
propagates alias, borrow, retain and release facts across edges, then uses the
shared ownership-safe rewrite helpers in `TailCallDetection.ml`.

The pass runs after reference-count insertion. It may move cleanup before the
tail call only when doing so cannot release a call argument. Otherwise the call
remains ordinary because cleanup after a jump would be unreachable.

The resulting operations carried in SSA blocks are `TailCall`, `IndirectTailCall`, and
`ClosureTailCall`. Direct calls lower to `B` on ARM64 and `JMP` on x86-64;
indirect calls lower to `BR` and indirect `JMP`, respectively.

Call-graph reachability and dead-code elimination must treat all three
tail-call forms as calls. Otherwise a reachable target could be removed even
though the generated jump still references it.

## Argument moves

Tail calls reuse the current frame while replacing argument locations. Those
assignments are parallel moves: swaps and longer cycles must not overwrite a
source before it is read. `TailArgMoves` first emits safe non-register sources,
then acyclic register moves, and finally breaks cycles with a temporary
register.

Direct self-recursive tail calls can instead become local control-flow loops;
see [self-recursion loop lowering](self-recursion.md).

## Ownership

A tail call returns directly to the current caller, so the current function
must finish all of its ownership work before jumping. Cleanup that overlaps a
tail-call argument blocks the transformation unless a more precise ownership
rule proves a transfer. Record- and tuple-accumulator loops, for example,
retain the initial borrowed value, release each replaced value, and transfer the
new owned value across the backedge. The same applies to a record, sum, tuple or
dictionary parameter that a self tail call replaces with a freshly built
value: it becomes owned loop state, so the old value is released before the
backedge instead of the new one after the call. Matches and self calls that
are not tail calls don't prevent this; such a call enters at the function's
entry and retains like any other caller. A string, list or dictionary that
every self tail call replaces with a value made in the call is owned the same
way, also next to a returned tuple accumulator, so a loop that maps a whole
list each pass keeps one list alive, not one per pass, and `List.fold` with a
`(Dict, count)` accumulator keeps one dictionary.

A self tail call that hands on a value read out of one that dies at the call,
like an interpreter's next code read out of a lookup result, would have to
release that result after the call. Such a function gets a second entry,
`<name>__owning`, that owns its loop state. The call retains the value,
releases what it was read out of, moves its owned arguments over and jumps
there. The owning entry retains nothing on entry, so only these jumps enter
it, and ordinary calls keep the borrowing entry and pay nothing. A list
argument gets this only as a field of a value made in the body, like
`loop (round.owners)` with a fresh `round`; traversals and accumulators keep
borrowing. In the owning entry, a self tail call that can't hand everything
over calls the borrowing entry instead. Its identity is the function's own with bit 62 set, outside
the range ordinals reach, so separately compiled units agree on it.

## Validation

`test/fixtures/e2e/tailcall.e2e` covers direct recursion, argument cycles,
higher-arity calls, generics, managed arguments, and floating-point arguments.
`test/fixtures/e2e/tco-refcounting.e2e` covers cleanup and constant-stack managed
loops. Focused cleanup-ordering tests live in
`test/compiler-passes/TailCallDetectionTests.ml`.
