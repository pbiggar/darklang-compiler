(* Shared type inventories and structural-record checking from WrittenTypeSupport.mli. *)
type locals = (AST.semanticType * AST.bindingId) StringOrder.Map.t

type checkedExpression =
  AST.semanticType * CheckedAST.expr * WrittenCheckingState.t

type functionSignature = {
  id : AST.functionId;
  traitMethod : (string * string) option;
  bounds : TraitCatalog.obligation list;
  typeParams : string list;
  parameters : AST.semanticType list;
  return : AST.semanticType;
}

type typeKind = RecordKind | SumKind | AliasKind

type typeEntry = {
  kind : typeKind;
  params : string list;
  path : string list;
  definition : WrittenTypes.typeDefinition;
  bounds : WrittenTypes.typeParamBound list;
  (* The type this one is an alias of because their contents are the same. *)
  sameAs : string option;
}

type typeInventory = typeEntry StringOrder.Map.t

(* Traits occupy their own identity catalog, never the nominal type inventory. *)
type traitSignature = {
  identity : string;
  methodOrder : string list;
  methodEffects : string list option StringOrder.Map.t;
  traitParams : string list;
  requirements : TraitCatalog.obligation list;
  methods : functionSignature StringOrder.Map.t;
}

type traitImplementation = {
  identity : string;
  traitName : string;
  selfType : AST.semanticType;
  typeParams : string list;
  bounds : TraitCatalog.obligation list;
  methodArguments : (AST.semanticType list * string list) StringOrder.Map.t;
  traitArgs : AST.semanticType list;
  methodFunctions : functionSignature StringOrder.Map.t;
}

(* Which `__` names a source may reference. darkc's own sources see every one;
   user and package code sees only those dark itself declares, so compiler
   helpers (raw memory, RawPtr, support modules) stay unreachable. *)
type internalAccess = { compilerSource : bool; darkDeclared : StringOrder.Set.t }

val compilerAccess : internalAccess

type globals = {
  traits : traitSignature StringOrder.Map.t;
  implementations : traitImplementation list;
  functions : functionSignature StringOrder.Map.t;
  values : locals;
  types : typeInventory;
  collidingCases : StringOrder.Set.t;
  internalAccess : internalAccess;
  typeParams : StringOrder.Set.t;
  modulePath : string list;
  bounds : TraitCatalog.obligation list;
  returnBoundary : (AST.bindingId * AST.semanticType) option;
}

val emptyGlobals : globals
val collidingCaseNames : typeInventory -> StringOrder.Set.t
val caseTag :
  StringOrder.Set.t -> typeInventory -> string -> string -> int -> int
val qualifiedFnName : WrittenTypes.qualifiedFnIdentifier -> string list
val hiddenInternal : internalAccess -> string list -> string option -> bool
val internalNameError : string list -> string
val functionName : globals -> string list -> string option
val resolveFunction : globals -> string list -> functionSignature option
val valueName : globals -> string list -> string option

val resolveValue :
  globals -> string list -> (AST.semanticType * AST.bindingId) option

val requireType :
  AST.semanticType option -> AST.semanticType -> (unit, string) result

val bareIntegerType :
  AST.semanticType option -> int64 -> (AST.semanticType, string) result

val isBare : Tokenizer.tokenRange -> bool

val checkedLiteral :
  AST.semanticType option ->
  WrittenCheckingState.t ->
  AST.semanticType ->
  CheckedAST.expr ->
  (checkedExpression, string) result

val typeReference :
  (string list ->
  string ->
  AST.semanticType list ->
  (AST.semanticType, string) result) ->
  StringOrder.Set.t ->
  WrittenTypes.typeReference ->
  (AST.semanticType, string) result

val collectWrittenTypeParams :
  string list -> WrittenTypes.typeReference -> string list

val resolveWrittenType :
  internalAccess ->
  typeInventory ->
  string list ->
  StringOrder.Set.t ->
  WrittenTypes.typeReference ->
  (AST.semanticType, string) result

val findNamedType :
  globals ->
  WrittenTypes.qualifiedTypeIdentifier ->
  (string * typeEntry, string) result

val resolveNamedType :
  globals ->
  AST.semanticType option ->
  WrittenTypes.qualifiedTypeIdentifier ->
  AST.semanticType list option ->
  (string * typeEntry * AST.semanticType list, string) result

val recordFields :
  internalAccess ->
  typeInventory ->
  typeEntry ->
  AST.semanticType list ->
  ((string * AST.semanticType) list, string) result

val structuralEqualityCompatible :
  globals -> AST.semanticType -> AST.semanticType -> bool

val convertStructuralRecord :
  globals ->
  AST.semanticType ->
  AST.semanticType ->
  CheckedAST.expr ->
  WrittenCheckingState.t ->
  (CheckedAST.expr * WrittenCheckingState.t, string) result

val dictKeyAdmissibleType : globals -> AST.semanticType -> bool

(* Dark has no partial application: a call given too few arguments raises when
   it runs. These are the interpreter's messages for it. *)
val tooFewArgumentsForFn : string -> int -> int -> string
val tooFewArgumentsForLambda : int -> int -> string

(* An expression of type [typ] that raises [message]. *)
val raiseAsFunction : string -> AST.semanticType -> CheckedAST.expr
