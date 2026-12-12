(* SSAInlining.mli - Inline eligible typed SSA functions at direct call sites. *)
val inlineProgramWithExternalCandidatesAndExclusions :
  InliningCommon.inliningConfig ->
  InliningCommon.functionInfo FunctionIdMap.t ->
  SSAANF.functionDef list ->
  SpecializationIdentity.FunctionSet.t ->
  ANF.functionDef list ->
  SSAANF.functionDef list ->
  SSAANF.functionDef list

(* Inline functions that exist only in SSA, such as a lambda body specialized
   for its known captures, into the functions [selected] accepts. *)
val inlineGeneratedInto :
  (AST.functionId -> bool) ->
  InliningCommon.inliningConfig ->
  InliningCommon.functionInfo FunctionIdMap.t ->
  SSAANF.functionDef list ->
  SpecializationIdentity.FunctionSet.t ->
  ANF.functionDef list ->
  SSAANF.functionDef list ->
  SSAANF.functionDef list
