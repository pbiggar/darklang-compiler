(* Source operator checking from WrittenOperatorSupport.ml, including structural equality. *)
module WT = WrittenTypes
module C = CheckedAST
open WrittenTypeSupport

let bind = Result.bind

(* Canonical mappings from the pinned interpreter's NumericTraits.ofInfix. *)
let traitMethod = function
  | WT.BinOp _ -> None
  | WT.InfixFnCall op ->
      let method_ =
        match op with
        | WT.ArithmeticPlus -> Some ("Add", "add")
        | WT.ArithmeticMinus -> Some ("Subtract", "subtract")
        | WT.ArithmeticMultiply -> Some ("Multiply", "multiply")
        | WT.ArithmeticDivide -> Some ("Divide", "divide")
        | WT.ArithmeticModulo -> Some ("Modulo", "modulo")
        | WT.ArithmeticPower -> Some ("Power", "power")
        | WT.ComparisonLessThan -> Some ("Compare", "lessThan")
        | WT.ComparisonLessThanOrEqual -> Some ("Compare", "lessThanOrEqualTo")
        | WT.ComparisonGreaterThan -> Some ("Compare", "greaterThan")
        | WT.ComparisonGreaterThanOrEqual ->
            Some ("Compare", "greaterThanOrEqualTo")
        | WT.BitwiseAnd -> Some ("BitwiseAnd", "bitwiseAnd")
        | WT.BitwiseOr -> Some ("BitwiseOr", "bitwiseOr")
        | WT.BitwiseXor -> Some ("BitwiseXor", "bitwiseXor")
        | WT.ShiftLeft -> Some ("ShiftLeft", "shiftLeft")
        | WT.ShiftRight -> Some ("ShiftRight", "shiftRight")
        | WT.ComparisonEquals | WT.ComparisonNotEquals -> None
      in
      Option.map
        (fun (traitName, methodName) ->
          ("Darklang.Stdlib." ^ traitName, methodName))
        method_

(* `Builtin.add(a, b)` and the like are the operators under another name. *)
let builtinInfix = function
  | "add" -> Some (WT.InfixFnCall WT.ArithmeticPlus)
  | "subtract" -> Some (WT.InfixFnCall WT.ArithmeticMinus)
  | "multiply" -> Some (WT.InfixFnCall WT.ArithmeticMultiply)
  | "divide" -> Some (WT.InfixFnCall WT.ArithmeticDivide)
  | "modulo" -> Some (WT.InfixFnCall WT.ArithmeticModulo)
  | "equals" -> Some (WT.InfixFnCall WT.ComparisonEquals)
  | "notEquals" -> Some (WT.InfixFnCall WT.ComparisonNotEquals)
  | "lessThan" -> Some (WT.InfixFnCall WT.ComparisonLessThan)
  | "lessThanOrEqualTo" -> Some (WT.InfixFnCall WT.ComparisonLessThanOrEqual)
  | "greaterThan" -> Some (WT.InfixFnCall WT.ComparisonGreaterThan)
  | "greaterThanOrEqualTo" ->
      Some (WT.InfixFnCall WT.ComparisonGreaterThanOrEqual)
  | "bitwiseAnd" -> Some (WT.InfixFnCall WT.BitwiseAnd)
  | "bitwiseOr" -> Some (WT.InfixFnCall WT.BitwiseOr)
  | "bitwiseXor" -> Some (WT.InfixFnCall WT.BitwiseXor)
  | "shiftLeft" -> Some (WT.InfixFnCall WT.ShiftLeft)
  | "shiftRight" -> Some (WT.InfixFnCall WT.ShiftRight)
  | _ -> None

let[@warning "-4"] checkOperator checkExpression checkedLiteral globals locals
    symbols expected infix left right =
  let check = checkExpression globals locals in
  let bare = function
    | WT.EInt64 (_, _, suffix) -> isBare suffix
    | _ -> false
  in
  (* a fraction takes a Float32 side's type; any other mismatch stays an error *)
  let fraction = function
    | WT.EFloat _ -> true
    | _ -> false
  in
  let arithmetic =
    match infix with
    | WT.InfixFnCall
        ( WT.ArithmeticPlus | WT.ArithmeticMinus | WT.ArithmeticMultiply
        | WT.ArithmeticDivide | WT.ArithmeticModulo | WT.ArithmeticPower
        | WT.BitwiseAnd | WT.BitwiseOr | WT.BitwiseXor | WT.ShiftLeft
        | WT.ShiftRight ) ->
        true
    | _ -> false
  in
  (* the left side of an arithmetic operator has the result's type, so a bare number
     there takes the right side's type or the result's *)
  let leftExpected =
    if not (bare left) || bare right then
      if arithmetic then expected else None
    else
      match check symbols None right with
      | Ok
          ( (( AST.TInt8 | AST.TUInt8 | AST.TInt16 | AST.TUInt16 | AST.TInt32
             | AST.TUInt32 | AST.TUInt64 | AST.TInt128 | AST.TUInt128
             | AST.TInt ) as typ),
            _,
            _ ) ->
          Some typ
      | _ -> None
  in
  let float32 = AST.TSum ("Float32", []) in
  let leftExpected =
    if not (fraction left) then leftExpected
    else if fraction right then
      if
        arithmetic
        && Option.map (WrittenCheckingState.resolve symbols) expected
           = Some float32
      then Some float32
      else leftExpected
    else
      match check symbols None right with
      | Ok (typ, _, _) when typ = float32 -> Some float32
      | _ -> leftExpected
  in
  bind (check symbols leftExpected left) (fun (leftType, checkedLeft, afterLeft) ->
      let rec needsEnumContext = function
        | WT.EEnum _ -> true
        | WT.ETuple (_, first, _, second, rest, _, _) ->
            List.exists needsEnumContext (first :: second :: List.map snd rest)
        | WT.EList (_, contents, _, _) ->
            List.exists (fun (item, _) -> needsEnumContext item) contents
        | _ -> false
      in
      let rightExpected =
        match infix with
        | WT.InfixFnCall (WT.ComparisonEquals | WT.ComparisonNotEquals) ->
            if
              needsEnumContext right || bare right
              || (fraction right && leftType = float32)
            then Some leftType
            else None
        | _ -> Some leftType
      in
      bind (check afterLeft rightExpected right)
        (fun (rightType, checkedRight, finalSymbols) ->
          let leftType = WrittenCheckingState.resolve finalSymbols leftType in
          let rightType = WrittenCheckingState.resolve finalSymbols rightType in
          let integer =
            List.mem leftType
              [
                AST.TInt;
                AST.TInt8;
                AST.TInt16;
                AST.TInt32;
                AST.TInt64;
                AST.TInt128;
                AST.TUInt8;
                AST.TUInt16;
                AST.TUInt32;
                AST.TUInt64;
                AST.TUInt128;
              ]
          in
          let unresolved =
            match leftType with
            | AST.TVar _ | AST.TInferenceVar _ -> true
            | _ -> false
          in
          let numeric = integer || leftType = AST.TFloat64 || unresolved in
          let mixed =
            (leftType = AST.TChar && rightType = AST.TString)
            || (leftType = AST.TString && rightType = AST.TChar)
          in
          let selection =
            match infix with
            | WT.BinOp WT.BinOpAnd -> (AST.And, leftType = AST.TBool, AST.TBool)
            | WT.BinOp WT.BinOpOr -> (AST.Or, leftType = AST.TBool, AST.TBool)
            | WT.InfixFnCall op -> (
                match op with
                | WT.ArithmeticPlus when leftType = AST.TString ->
                    (AST.StringConcat, rightType = AST.TString, AST.TString)
                | WT.ArithmeticPlus -> (AST.Add, numeric, leftType)
                | WT.ArithmeticMinus -> (AST.Sub, numeric, leftType)
                | WT.ArithmeticMultiply -> (AST.Mul, numeric, leftType)
                | WT.ArithmeticDivide -> (AST.Div, numeric, leftType)
                | WT.ArithmeticModulo -> (AST.Mod, numeric, leftType)
                | WT.ArithmeticPower -> (AST.Pow, numeric, leftType)
                | WT.BitwiseAnd -> (AST.BitAnd, integer || unresolved, leftType)
                | WT.BitwiseOr -> (AST.BitOr, integer || unresolved, leftType)
                | WT.BitwiseXor -> (AST.BitXor, integer || unresolved, leftType)
                | WT.ShiftLeft -> (AST.Shl, integer || unresolved, leftType)
                | WT.ShiftRight -> (AST.Shr, integer || unresolved, leftType)
                | WT.ComparisonEquals ->
                    ( AST.Eq,
                      structuralEqualityCompatible globals leftType rightType
                      && not mixed,
                      AST.TBool )
                | WT.ComparisonNotEquals ->
                    ( AST.Neq,
                      structuralEqualityCompatible globals leftType rightType
                      && not mixed,
                      AST.TBool )
                | WT.ComparisonLessThan -> (AST.Lt, numeric, AST.TBool)
                | WT.ComparisonLessThanOrEqual -> (AST.Lte, numeric, AST.TBool)
                | WT.ComparisonGreaterThan -> (AST.Gt, numeric, AST.TBool)
                | WT.ComparisonGreaterThanOrEqual ->
                    (AST.Gte, numeric, AST.TBool))
          in
          let dispatch =
            match traitMethod infix with
            | None -> None
            | Some (traitName, methodName) ->
                let fast =
                  integer
                  || leftType = AST.TFloat64
                     && infix <> WT.InfixFnCall WT.ArithmeticModulo
                  || leftType = AST.TString
                     && infix = WT.InfixFnCall WT.ArithmeticPlus
                in
                let custom =
                  match leftType with
                  | AST.TRecord _ | AST.TSum _ | AST.TList _ | AST.TDict _
                  | AST.TTuple _ | AST.TFunction _ ->
                      true
                  | _ -> false
                in
                let use =
                  (not fast)
                  && (custom
                     || WrittenTraitSupport.proofAvailable globals
                          (WrittenCheckingState.symbols finalSymbols)
                          traitName leftType)
                in
                if
                  use && leftType <> AST.TNever && rightType <> AST.TNever
                  && Option.is_some
                       (resolveFunction globals
                          (String.split_on_char '.'
                             (traitName ^ "." ^ methodName)))
                then Some (traitName, methodName)
                else None
          in
          (* Main's `**` on Int128 and UInt128 is their Power implementation. *)
          let dispatch =
            match (dispatch, selection) with
            | None, (AST.Pow, _, _)
              when leftType = AST.TInt128 || leftType = AST.TUInt128 ->
                Some ("Darklang.Stdlib.Power", "power")
            | _ -> dispatch
          in
          match dispatch with
          | Some (traitName, methodName) ->
              let range =
                {
                  Tokenizer.start = (WT.exprRange left).Tokenizer.start;
                  end_ = (WT.exprRange right).Tokenizer.end_;
                }
              in
              WrittenCallSupport.checkNamed checkExpression checkedLiteral
                globals locals symbols expected range
                (WrittenTraitSupport.namedMethod range traitName methodName)
                [] [ left; right ]
          | None -> (
              match selection with
              | _ when leftType = AST.TNever ->
                  checkedLiteral expected finalSymbols AST.TNever checkedLeft
              | _ when rightType = AST.TNever ->
                  checkedLiteral expected finalSymbols AST.TNever
                    (C.Sequence (checkedLeft, checkedRight))
              | AST.Pow, _, _ when leftType = AST.TInt128 ->
                  Error "Cannot perform numeric operation on Int128 and Int128"
              | AST.Pow, _, _ when leftType = AST.TUInt128 ->
                  Error
                    "Cannot perform numeric operation on UInt128 and UInt128"
              | ((AST.Eq | AST.Neq) as op), true, resultType
                when match leftType with
                     | AST.TList _ | AST.TTuple _ | AST.TRecord _ | AST.TSum _
                     | AST.TDict _ | AST.TVar _ | AST.TInferenceVar _
                     | AST.TFunction _ ->
                         true
                     | _ -> false ->
                  let normalized =
                    if
                      Option.is_none
                        (Unification.reconcileTypes None leftType rightType)
                      && structuralEqualityCompatible globals leftType rightType
                    then
                      convertStructuralRecord globals leftType rightType
                        checkedRight finalSymbols
                    else Ok (checkedRight, finalSymbols)
                  in
                  bind normalized (fun (rightValue, symbols) ->
                      let marker =
                        ComparisonPlanning.internalTypeAppMarkerName
                          ComparisonPlanning.EqHelperDispatch
                      in
                      let id, symbols =
                        WrittenCheckingState.internFunction marker symbols
                      in
                      let equality =
                        C.TypeApp
                          ( id,
                            [ C.checkedType leftType ],
                            NonEmptyList.fromList [ checkedLeft; rightValue ] )
                      in
                      checkedLiteral expected symbols resultType
                        (if op = AST.Neq then C.UnaryOp (AST.Not, equality)
                         else equality))
              | op, true, resultType ->
                  let required =
                    match op with
                    | AST.Add | AST.Sub | AST.Mul | AST.Div | AST.Mod | AST.Pow
                    | AST.Shl | AST.Shr | AST.BitAnd | AST.BitOr | AST.BitXor
                    | AST.Lt | AST.Gt | AST.Lte | AST.Gte ->
                        WrittenCheckingState.requireOperator op leftType
                          finalSymbols
                    | _ -> Ok finalSymbols
                  in
                  bind required (fun symbols ->
                      checkedLiteral expected symbols resultType
                        (C.BinOp (op, checkedLeft, checkedRight)))
              | (AST.Eq | AST.Neq), false, _ when mixed ->
                  Error "Cannot compare Char and String"
              | _ -> Error "Operator is unavailable for this type")))

(* `&&` and `||` evaluate their right side only when it decides the result, so
   a non-Bool side raises the interpreter's error only once it runs. *)
let[@warning "-4"] check checkExpression checkedLiteral globals locals symbols
    expected infix left right =
  match infix with
  | WT.BinOp ((WT.BinOpAnd | WT.BinOpOr) as op) when not globals.checked ->
      let check = checkExpression globals locals in
      let spelling, operator =
        if op = WT.BinOpAnd then ("&&", AST.And) else ("||", AST.Or)
      in
      let operand symbols side expr =
        defer globals check symbols AST.TBool expr
          (check symbols (Some AST.TBool) expr)
          (fun actual ->
            raising
              ("`" ^ spelling ^ "` only works on Bools, but its " ^ side
             ^ " side is " ^ withArticle actual)
              actual)
      in
      bind (operand symbols "left" left) (fun (leftType, left, symbols) ->
          if WrittenCheckingState.resolve symbols leftType = AST.TNever then
            checkedLiteral expected symbols AST.TNever left
          else
            bind (operand symbols "right" right) (fun (_, right, symbols) ->
                checkedLiteral expected symbols AST.TBool
                  (C.BinOp (operator, left, right))))
  | _ ->
      checkOperator checkExpression checkedLiteral globals locals symbols
        expected infix left right
