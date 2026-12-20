(* ANFAccumulatorLowering.mli - Generate recursion helpers before SSA construction. *)
val lower :
  int64 ->
  ANFConstants.optimizeContext ->
  SpecializationIdentity.FunctionSet.t ->
  AST.functionId StringOrder.Map.t ->
  ANF.program ->
  ANF.program
