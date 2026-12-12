(* ConstantData.mli - Build large constant values from data instead of code. *)
val rewriteProgram :
  TypeRegistries.functionIdRegistry -> ANF.program -> ANF.program
