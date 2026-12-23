(* Construct checked source from validated interpreter syntax. *)
type environment

val includeAllocatedFunctions : CheckedAST.symbols -> environment -> environment

(* Mark these `__` names of a compiler-source environment as dark's own, so
   user code checked against it may reference them. *)
val declareDarkInternals : StringOrder.Set.t -> environment -> environment

val checkClosedProgram :
  Validation.validatedSourceFile ->
  (AST.semanticType * CheckedAST.program, string) result

val checkSimpleProgram :
  bool ->
  Validation.validatedSourceFile ->
  (AST.semanticType * CheckedAST.program, string) result

(* [only] as WrittenDeclarations.checkItems has it. *)
val checkSourceUnitsWithBase :
  ?only:(string -> bool) ->
  ?checked:bool ->
  environment option ->
  bool ->
  bool ->
  Validation.validatedSourceFile list ->
  (AST.semanticType * CheckedAST.program * environment, string) result

val checkSourceUnits :
  bool ->
  bool ->
  Validation.validatedSourceFile list ->
  (AST.semanticType * CheckedAST.program, string) result

val typeCheckEnvironment : CheckedAST.program -> Types.typeCheckEnv
