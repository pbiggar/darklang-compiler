# Type Checking

This document describes the type checking pass in the Dark compiler.

## Overview

The compiler checks declared function signatures and infers local bindings,
unannotated lambda parameters and generic uses from bodies and contextual
constraints. Named function declarations can carry parameter and return
annotations; ordinary local value annotations are rejected. See the
[binding contract](../../compatibility/language/bindings.md) for source syntax.

For example, `let increment = fun x -> x + 1L in increment 2L` infers an Int64
parameter and result. Generic arithmetic requirements can also be refined by
later uses, as covered by `forward-arithmetic-inference.e2e`.

## Design Philosophy

- Preserve written annotations separately from inferred and resolved types.
- Unify generic and local inference variables with contextual constraints.
- Enforce statically knowable type and match errors ahead of execution,
  except the type errors the interpreter finds only as it runs (below).

## Type representations

Source type syntax is defined in
`src/frontend/interpreter/WrittenTypes.ml`. Resolved semantic
types are defined in `src/AST.ml`:

```ocaml
type semanticType =
  | TInt8
  | TInt16
  | TInt32
  | TInt64
  | TInt128
  | TInt
  | TUInt8
  | TUInt16
  | TUInt32
  | TUInt64
  | TUInt128
  | TBool
  | TFloat64
  | TString
  | TBlob
  | TChar
  | TDateTime
  | TUnit
  | TNever
  | TFunction of semanticType list * semanticType
  | TTuple of semanticType list
  | TRecord of string * semanticType list
  | TSum of string * semanticType list
  | TList of semanticType
  | TStream of semanticType
  | TVar of string
  | TInferenceVar of string * string
  | TInternalRawPtr
  | TDict of semanticType * semanticType
```

The interpreter parser returns `WrittenTypes`; `WrittenChecking` resolves
source annotations and names directly into `CheckedAST.program`. `TNever` is
a semantic bottom type and cannot occur in written source. `TInternalRawPtr` is an
internal-signature capability: public parsing rejects `RawPtr`, while
privileged compiler sources use it for the unsafe runtime-support layer.

`Blob` is the sole binary type. Blob equality is admitted as handle identity;
there is no `Bytes` type or function namespace.

`Stream<'a>` is opaque: it has no constructors or patterns, is never traversed
by equality, and renders without forcing. Equality and inequality compare
handle identity; ordering is rejected during AOT type checking.

## Type Registries

The type checker maintains several registries:

### TypeEnv
Maps variable names to types:
```ocaml
type typeEnv = AST.semanticType StringOrder.Map.t
```

### TypeRegistry
Maps record type names to field definitions:
```ocaml
type typeRegistry = (string * AST.semanticType) list StringOrder.Map.t
```

### SumTypeRegistry
Maps sum type names to variants:
```ocaml
type sumTypeRegistry = (string * int * AST.semanticType list) list StringOrder.Map.t
```

### VariantLookup
Maps variant names to their containing type:
```ocaml
type variantLookup = (string * string list * int * AST.semanticType list) StringOrder.Map.t
```

## Type Checking Algorithm

### Function Definitions
```dark
let add (a: Int64) (b: Int64) : Int64 = a + b
```
1. Add parameters to type environment
2. Check body expression
3. Verify return type matches declared type

### Let Bindings
```dark
let x = 5 in x + 1
```
1. Infer type of value expression
2. Add binding to environment
3. Check body with extended environment

### Binary Operations
```dark
a + b
```
1. Check left operand type
2. Check right operand type
3. Verify compatible types for operator
4. Return result type

### Unary Operations
```dark
Stdlib.Int64.bitwiseNot x
```
1. Check operand type
2. Verify the operator is valid for that type
3. Preserve the operand integer width for sized integer unary operators (for example `UInt8`)

### Function Calls
```dark
add 1L 2L
```
1. Look up function signature
2. Check argument types match parameter types
3. Return declared return type

## Too Few Arguments

Dark has no partial application. A call given fewer arguments than its
function takes runs the arguments it has and then raises the interpreter's
error (`add expects 2 arguments, but got 1 argument; to supply the rest later,
write a lambda`); a lambda called short raises `Lambda expects ...`. The
expression keeps the function type the rest would have given, so the program
still type-checks as written. With `--checked`, a short call is rejected during
source checking. `p.method`, a method with its receiver bound, is still a
function value.

## Type Errors Found as the Interpreter Runs

The interpreter checks some types only when it gets to them, so code with an
ill-typed part runs until that part does. darkc compiles such a part to run
and then raise the interpreter's error, typed as the code around it expects:

| Part | Raises |
|------|--------|
| a non-Bool side of `&&` or `\|\|` | `` `&&` only works on Bools, but its right side is an Int64 `` |
| a non-Bool `if` condition | `A condition must be a Bool, but got a Unit (())` |
| what a lambda passed to a fn returns, when it isn't the parameter's result type | ``f's 2nd parameter `fn` returned Int64 (0), but should return Bool`` |
| a name the body reads where nothing binds it | ``There is no variable named `y` `` |

So `false && 5` is `false`, and `true && 5` raises. A part is deferred only
when it is well-typed on its own. Everything else stays a compile error: parse
errors, a call of a fn darkc can't find, argument and record types, `if`
branches of two types (the interpreter gives either back, with no error to
raise), and match pattern and arm type validation.

With `--checked`, the compiler rejects the deferred type errors above and
non-exhaustive matches during source checking, including errors in unreachable
operands or unused callbacks.

## Generic Functions

Generic functions use type parameters:

```dark
let identity<'T> (x: T) : T = x
```

At call sites, type arguments can be explicit or inferred from argument types,
and in some contexts from the expected return type:
```dark
identity<Int64> 42  // Explicit
identity 42         // Inferred from argument
```

### Freshening

When instantiating generic functions, type parameters are freshened to avoid
capture:
```ocaml
val freshenTypeParams : string option -> string list -> string list * string StringOrder.Map.t
```

### Local Unification

Generic calls use local unification to match parameter and return type patterns
against concrete call-site types:

```ocaml
type substitution = AST.semanticType StringOrder.Map.t
val unifyTypes : AST.semanticType -> AST.semanticType -> (Types.substitution, string) result
val applySubst : substitution -> AST.semanticType -> AST.semanticType
```

This supports generic type argument inference without introducing whole-program
constraint solving.

## Error Types

```ocaml
type typeError =
  | TypeMismatch of AST.semanticType * AST.semanticType * string
  | IfBranchTypeMismatch of AST.semanticType * AST.semanticType
  | UndefinedVariable of string | UndefinedCallTarget of string | MissingTypeAnnotation of string
  | InvalidOperation of string * AST.semanticType list
  | IncompatibleEqualityOperands of AST.semanticType * AST.semanticType
  | IncompatibleOrderingOperands of AST.semanticType * AST.semanticType
  | ResolutionFailure of NameResolution.resolutionError | GenericError of string
```

## Type Inference for Expressions

| Expression | Inferred Type |
|------------|---------------|
| `42` | TInt64 |
| `true` | TBool |
| `"hello"` | TString |
| `3.14` | TFloat64 |
| `()` | TUnit |
| `(a, b)` | TTuple [type(a), type(b)] |
| `[1, 2, 3]` | TList TInt64 |
| `a + b` | TInt64 (arithmetic) or TString (concat) |
| `a == b` | TBool |

## Implementation Files

| File | Purpose |
|------|---------|
| `src/frontend/WrittenChecking.ml` | Source-checking entry points |
| `src/frontend/WrittenExpressions.ml` | Forward expression checking |
| `src/frontend/WrittenCheckingState.ml` | Immutable unification state and deferred operator requirements |
| `src/frontend/WrittenDeclarations.ml` | Declaration validation and function checking |
| `src/AST.ml` | Type definitions |

## Key Functions

| Function | Purpose |
|----------|---------|
| `WrittenExpressions.checkExpression` | Check an expression directly into CheckedAST |
| `WrittenDeclarations.checkItems` | Check declarations and entry expressions |
| `unifyTypes` | Check type compatibility and collect substitutions |
| `applySubst` | Apply type variable substitution |
| `freshenTypeParams` | Give each generic-call instantiation distinct inference identities without scanning the caller environment |

Arithmetic with unresolved operands records an operator requirement in the
forward checking state. Both operands and the result share a type; later
evidence resolves that type without a preliminary lambda-body scan. Concrete
types must support the recorded operator. For example, `(a - b) - c` can begin
with unknown `a` and `b` and resolve both to Int64 when `c` is Int64.
Unconstrained numeric operands default to Int64, same as unsuffixed literals;
this only happens when no value of that type can exist at runtime.

Specialization removes provably unused callbacks in calls with known value
arguments before closure conversion. An unresolved operation that remains
executable must fail during ANF lowering; lowering never guesses an integer
representation. Package-catalog generated declarations use the same source
checker. The former AST-program checker and its private checking modules have
been removed.
