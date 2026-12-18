# Pattern Matching

This document describes how the Dark compiler handles pattern matching in
`match` expressions.

## Overview

Pattern matching allows destructuring and conditional dispatch on values.
The compiler compiles `match` expressions to nested if-else chains with
variable bindings.

## Pattern Types

Defined in `src/AST.ml`:

```ocaml
type pattern =
  | PUnit
  | PWildcard
  | PVar of string
  | PConstructor of string * pattern list
  | PResolvedConstructor of string * string * int * pattern list
  | PInt64 of int64
  | PBigInt of Z.t
  | PInt128Literal of Z.t
  | PInt8Literal of int
  | PInt16Literal of int
  | PInt32Literal of int32
  | PUInt8Literal of int
  | PUInt16Literal of int
  | PUInt32Literal of int64
  | PUInt64Literal of int64
  | PUInt128Literal of Z.t
  | PBool of bool
  | PString of string
  | PChar of string
  | PFloat of float
  | PTuple of pattern list
  | PList of pattern list
  | PListCons of pattern list * pattern
  | POr of pattern nonEmptyList
```

## Match Compilation

Implemented in `src/passes/anf/lowering/PatternLowering.ml`.

### Algorithm

1. **Evaluate scrutinee**: Compile the expression being matched
2. **For each case**: Generate condition check and body
3. **Pattern bindings**: Extract variables from pattern into scope
4. **Fall-through**: Try next pattern if current doesn't match

### Example Compilation

```dark
match x with
| 0 -> "zero"
| n -> "other"
```

Compiles to:
```
let scrutinee = x in
if scrutinee == 0 then
    "zero"
else
    let n = scrutinee in
    "other"
```

## Binding Extraction

The `extractAndCompileBody` function recursively extracts variable bindings:

### Variable Pattern
```dark
| x -> x + 1
```
Binds `x` to the scrutinee value.

### Tuple Pattern
```dark
| (a, b) -> a + b
```
Binds `a` to `scrutinee.0`, `b` to `scrutinee.1`.

### Constructor Pattern
```dark
| Some(x) -> x
| None -> 0
```
Checks the tag, then extracts each declared field in order. A single tuple
field remains one `PTuple` element in the constructor's field list.

### Record Pattern Type Preservation

When `inferType` analyzes a `match` expression, record field bindings must use
the concrete field types from the record definition. Do not default record
fields to `Int64`.

If a string field is inferred as `Int64`, later equality lowering will emit
primitive pointer equality (`==`) instead of canonical buffer equality, producing incorrect
results for equal-but-distinct strings.

### Pattern Grouping Type Preservation

Grouped alternatives (`| pat1 | pat2 -> body`) must only contribute bindings
from alternatives that can structurally match the scrutinee type. If an
alternative is impossible (for example tuple arity mismatch), it must not add
fabricated bindings with default types such as `Int64`.

Grouped alternatives are desugared into sequential single-pattern cases during
ANF lowering. Statically impossible alternatives must be dropped before body
compilation; otherwise unreachable branches can still trigger spurious errors.

List alternatives in grouped patterns follow the same rule. For example,
`match 42 with | 0 | [_] -> ...` must not crash while extracting bindings for
`[_]`, and must treat the list alternative as a non-match for the `Int64`
scrutinee.

### `as`, Record and Decimal Patterns

`p as n`, `{ field = p, … }` and Decimal literals have no lowering of their own.
The checker (`WrittenCollectionSupport.withoutStructuralTests`) puts a variable
in their place, tests them in the arm's guard and matches them again in the
body to bind their names:

```dark
| Some({ age = 30, name }) -> name
```

is checked as

```dark
| Some(p) when (match p.age with | 30 -> true | _ -> false) ->
    let name = p.name in name
```

A Decimal literal is tested with `==`, so `1.1dec` matches `1.10dec`. A
Float32 literal is the `FLOAT32` case of its Float64 value. Exhaustiveness is
decided on the patterns as written, where a record covers like the tuple of
its fields.

### List Pattern
```dark
| [] -> 0
| h :: t -> h
```
Checks the native list length, then extracts the head and canonical tail through
the private skew-list operations.

## Exhaustiveness Checking

The compiler lowers an exhausted match to the standard nonexhaustive-match
runtime failure. Statically invalid pattern/type combinations are rejected
during AOT type checking.

### Exhaustive Patterns
- Wildcard `_` or variable `x` in final position
- All variants of a sum type covered
- All list cases covered (empty + cons)

### Non-Exhaustive Example
```dark
match opt with
| Some(x) -> x   // AOT type error: None is uncovered
```

The type checker proves coverage over Bool, tuples, exact and cons list
shapes, sum constructors (including instantiated generic payloads), and nested
constructor/tuple decision matrices. A guarded arm never contributes coverage,
because its guard may be false. Any match that cannot be proved exhaustive is
rejected with `Non-exhaustive match expression` before ANF lowering; the
runtime non-exhaustive fallback is therefore unreachable for valid programs.

Unit, wildcard and variable patterns are the direct irrefutable base cases.
Structural tuple and constructor coverage is proved by the surrounding pattern
analysis:

```ocaml
let patternAlwaysMatches = function
  | CheckedAST.PUnit | CheckedAST.PWildcard | CheckedAST.PVariable _ -> true
  | _ -> false
```

## Guard Clauses

Patterns can have optional `when` guards:

```dark
match n with
| x when x > 0 -> "positive"
| x when x < 0 -> "negative"
| _ -> "zero"
```

Guards are evaluated after pattern match but before body execution.

## Interpreter Parity Boundary

Semantic comparison baseline: `darklang/dark@04fbe9dcc995c6188757d583e273cbd30a3e2d3d`.

Pinned interpreter evidence is in
`backend/src/LibExecution/ProgramTypes.fs:271` (the recursive pattern union),
`backend/src/LibParser/Parser.fs:936` (or-pattern precedence),
`backend/src/LibParser/Parser.fs:953` (bare tuple patterns),
`backend/src/LibParser/Validation.fs:147` (duplicate and alternative-binding
validation), `backend/src/LibExecution/Interpreter.fs:541` (left-to-right
alternatives with failed-binding rollback),
`backend/src/LibExecution/ProgramTypesToRuntimeTypes.fs:1009` (pattern then
guard then body decision order), and `backend/src/LibExecution/Interpreter.fs:1961`
plus `packages/darklang/prettyPrinter/runtimeError.dark:253` (observable
non-exhaustive failure). Current compiler anchors are `src/AST.ml`,
`src/frontend/interpreter/Parser.ml`, `src/frontend/checking/CheckMatches.ml`, and
`src/passes/anf/lowering/PatternLowering.ml`.

The public grammar accepts unit, literal, variable, wildcard, parenthesized or
bare tuple, exact list, cons, constructor, nested, guarded, and recursive
alternative patterns. Nested alternatives are expanded in source order into
sequential arm alternatives before type checking; the Cartesian expansion of
tuple/list/constructor children preserves interpreter precedence and makes the
successfully matched alternative supply the guard and body bindings. Each
alternative must bind exactly the same usable names.
Repeated usable names in one pattern are rejected, while names beginning with
`_` are ignored by duplicate and alternative binding-set validation (but bind
normally within the alternative that contains them). Record matching binds the
whole record (then uses field access); record destructuring and ellipsis/rest
record syntax are not public patterns.

The scrutinee is evaluated once. Cases, alternatives, and nested structural
tests run left to right. A successful structural match introduces its bindings
only for that arm's guard and body. The Boolean guard runs once after those
bindings are available; a false guard falls through. Only the first eligible
body executes. The compiler requires every possible value to select an
unguarded arm, so an unmatched value is a compile-time error rather than a
runtime match failure.

The compiler deliberately retains one AOT-only timing divergence: all arms are
type checked, including arms which the interpreter would not reach. Invalid
patterns, duplicate bindings, alternative binding-set differences, and
non-Boolean guards therefore diagnose during compilation rather than becoming
runtime decisions. This is an intentional compiler extension in diagnostic
timing, not an additional runtime pattern form.

This phase boundary is part of the compiler contract, not an enablement gap.
Focused local cases use strict `compileerror=` expectations, while imported
interpreter cases use adjacent `#compileerror=` overrides. Both forms reject a
runtime failure, preventing exhaustiveness or arm validation from silently
moving out of AOT type checking.

## Tuple Pattern Compilation

```dark
match t with
| (a, b, c) -> a + b + c
```

1. Bind `a = TupleGet(t, 0)`
2. Bind `b = TupleGet(t, 1)`
3. Bind `c = TupleGet(t, 2)`
4. Compile body with extended environment

## List Pattern Compilation

### Exact List Pattern
```dark
match list with
| [a, b] -> a + b  // Matches exactly 2-element list
```

Checks length, then extracts each element.

### Cons Pattern
```dark
match list with
| h :: t -> h   // Matches non-empty list
| [] -> 0
```

1. Check that the cached list length covers every normalized cons head.
2. Extract each head through the typed private skew-list accessor.
3. Advance with the private tail operation and bind or match the canonical
   remaining list.

List-cons lowering requires the scrutinee type to be `TList _`. It must not
silently default to `Int64` when list element type information is missing.
When the scrutinee is inferred from an `if` expression, branch type inference
must reconcile both branches so list element types are preserved for pattern
bindings.

For top-level list patterns, unresolved scrutinee types (`TVar`) must preserve
unresolved element types in ANF lowering (`__list_elem_*`) instead of
defaulting to `Int64`.

For top-level tuple patterns on unresolved scrutinee types (`TVar`), type
checking must preserve per-slot unresolved element types (`__tuple_elem_*`)
when extracting bindings. Dropping those bindings causes false `undefined
variable` errors in match bodies.

Tuple destructuring inside list-cons heads (for example, `(a, b) :: rest`)
uses the tuple element type from the list element type. If tuple arity does not
match (for example `(a, b, c) :: rest` against a list of 2-tuples), the
pattern is treated as a non-match and falls through to later cases. The ANF
lowering does not default missing tuple element types to `Int64`.

List structure must always be traversed through the typed private list
operations before tuple fields are projected from an element. Treating a list
node itself as a tuple once caused list-of-tuples patterns to read structural fields
as user values. The public regression coverage lives in the list-pattern and
`List.zip` E2E cases.

When list element type is still unresolved (for example `TVar "t"` from match
inference), tuple head bindings must still be created with unresolved per-slot
types. Dropping those bindings causes false `undefined variable` errors in
branch bodies.

The same rule applies to nested list/list-cons bindings in constructor payloads.
If the payload source type is unresolved (`TVar`) or runtime-error-typed, ANF
lowering must propagate unresolved list element types instead of defaulting to
`Int64`.

The same non-match behavior applies when tuple destructuring appears inside
guarded list patterns (`when ...`): mismatched tuple arity must fall through
instead of binding extra elements as `Int64`.

This also applies to constructor payloads inside list patterns. For example,
`Some (x, y) :: rest` against `List<Option<Int64>>` is statically
impossible and must compile as a non-match, rather than matching `Some` and
binding tuple payload fields with a default `Int64` type.

## Constructor Pattern Compilation

```dark
type Color = Red | Green | Blue of Int64

match c with
| Red -> 0
| Green -> 1
| Blue(n) -> n
```

1. Load tag from `HeapLoad(c, 0)`
2. Compare tag to variant's tag number
3. If match with payload, extract: `HeapLoad(c, 8)`

## Implementation Files

| File | Purpose |
|------|---------|
| `src/AST.ml` | Pattern type definitions |
| `src/passes/anf/lowering/PatternLowering.ml` | Match compilation, exhaustiveness, and binding extraction |

## Tests

- `test/fixtures/e2e/adts.e2e` - Constructor patterns
- `test/fixtures/e2e/tuples.e2e` - Tuple patterns
- `test/fixtures/e2e/lists.e2e` - List patterns
