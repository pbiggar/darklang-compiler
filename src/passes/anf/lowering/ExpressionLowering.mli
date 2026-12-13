(* ExpressionLowering.mli - Lower expressions while delegating recursive children through typed callbacks. *)
val destructionInert :
  LoweringPrimitives.sumMetadata ->
  TypeRegistries.typeNameRegistry ->
  SpecializationIdentity.FunctionSet.t ->
  CheckedAST.expr ->
  TypeRegistries.varEnv ->
  TypeRegistries.typeRegistry ->
  LoweringPrimitives.variantLookup ->
  TypeRegistries.functionRegistry ->
  TypeRegistries.functionNameRegistry ->
  AST.moduleRegistry ->
  bool

val lowerExpression :
  LoweringCallbacks.expressionLowerer ->
  LoweringCallbacks.atomLowerer ->
  LoweringCallbacks.boundAtomLowerer ->
  LoweringCallbacks.boundAtomLowerer ->
  TypeRegistries.functionIdRegistry ->
  LoweringCallbacks.expressionLowerer
