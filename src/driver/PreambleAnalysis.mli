(* PreambleAnalysis.mli - Check reusable source preambles against explicit base environments. *)
val analyzePreamble :
  ?checked:bool ->
  bool ->
  CompilationContexts.stdlibResult ->
  string ->
  (CompilationContexts.preambleAnalysis, string) result

val analyzeSources :
  ?checked:bool ->
  bool ->
  CompilationContexts.stdlibResult ->
  Validation.validatedSourceFile list ->
  (CompilationContexts.preambleAnalysis, string) result
