(* Continuations.mli - Substitute ANF return continuations without changing lexical joins. *)
val isSupportedJoinArgumentType : AST.semanticType -> bool
val bindReturns : ANF.aExpr -> (ANF.atom -> ANF.aExpr) -> ANF.aExpr
val wrapBindings : (ANF.tempId * ANF.cExpr) list -> ANF.aExpr -> ANF.aExpr

(* each return becomes a jump to [target], its value typed as [typ] *)
val returnsToTypedJumps :
  ANF.tempId ->
  AST.semanticType ->
  ANF.aExpr ->
  ANF.varGen ->
  ANF.aExpr * ANF.varGen

val jumpsTo : ANF.tempId -> ANF.aExpr -> int
val replaceJumps : ANF.tempId -> ANF.aExpr -> ANF.aExpr -> ANF.aExpr

(* whether [expr] has fewer than [limit] nodes *)
val isSmall : int -> ANF.aExpr -> bool
