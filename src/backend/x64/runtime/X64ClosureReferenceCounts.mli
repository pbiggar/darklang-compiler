val closureCaptureTypesFromParams :
  LIR.functionDef list -> AST.semanticType list StringOrder.Map.t

val payloadMarkerOfSize : int -> X86_64.instr
val payloadMarker : LIR.functionDef -> X86_64.instr

val generateClosureRefCountIncHelper : unit -> X86_64.instr list

val generateClosureRefCountDecHelper :
  bool ->
  LIR.recordRegistry ->
  MemoryModel.rcSumShapeRegistry ->
  AST.semanticType list StringOrder.Map.t ->
  X86_64.instr list
