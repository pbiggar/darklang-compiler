(* Direct checked declarations and source-unit composition from WrittenDeclarations.mli. *)
type environment

type expressionChecker =
  WrittenTypeSupport.globals ->
  WrittenTypeSupport.locals ->
  CheckedAST.symbols ->
  AST.semanticType option ->
  WrittenTypes.expr ->
  (AST.semanticType * CheckedAST.expr * CheckedAST.symbols, string) result

val includeAllocatedFunctions : CheckedAST.symbols -> environment -> environment
val declareDarkInternals : StringOrder.Set.t -> environment -> environment

val predeclareTypes :
  WrittenSource.item list -> (WrittenTypeSupport.typeInventory, string) result

val checkTypeDeclaration :
  WrittenTypeSupport.internalAccess ->
  WrittenTypeSupport.typeInventory ->
  StringOrder.Set.t ->
  CheckedAST.symbols ->
  string list ->
  WrittenTypes.typeDecl ->
  (CheckedAST.topLevel * CheckedAST.symbols, string) result

val predeclareFunctions :
  WrittenTypeSupport.internalAccess ->
  WrittenTypeSupport.typeInventory ->
  WrittenSource.item list ->
  CheckedAST.symbols ->
  ( WrittenTypeSupport.functionSignature StringOrder.Map.t * CheckedAST.symbols,
    string )
  result

val checkFunction :
  expressionChecker ->
  WrittenTypeSupport.globals ->
  CheckedAST.symbols ->
  string list ->
  WrittenTypes.fnDecl ->
  (CheckedAST.functionDef * CheckedAST.symbols, string) result

val attachRecursiveGroups : CheckedAST.program -> CheckedAST.program

(* With [only], fn bodies it rejects are not checked, and the program lacks them. *)
val checkItems :
  ?only:(string -> bool) ->
  expressionChecker ->
  environment option ->
  bool ->
  bool ->
  WrittenSource.item list ->
  (AST.semanticType * CheckedAST.program * environment, string) result
