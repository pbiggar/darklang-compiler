(* Complete direct source-expression checking with contextual inference. *)
[@@@warning "-4"]

module WT = WrittenTypes
module C = CheckedAST
open! WT
module M = StringOrder.Map
module S = StringOrder.Set
open! WrittenTypeSupport

let bind = Result.bind
let map = Result.map

(*
   The success payload does not exist for these constructors.
   TNever keeps the type precise while the runtime reports the failed unwrap.
*)
let rec checkExpression (globals : globals) locals symbols expected expression =
  let locals =
    M.map
      (fun (typ, id) -> (WrittenCheckingState.resolve symbols typ, id))
      locals
  in
  let expected = Option.map (WrittenCheckingState.resolve symbols) expected in
  let functionValue (signature : functionSignature) symbols =
    let typ = AST.TFunction (signature.parameters, signature.return) in
    if signature.typeParams = [] then
      WrittenTypeSupport.checkedLiteral expected symbols typ
        (C.FuncRef signature.id)
    else
      let fresh, symbols =
        WrittenCheckingState.freshenType S.empty typ symbols
      in
      bind
        (Unification.inferTypeArgs signature.typeParams [ typ ] [ fresh ] None
           None) (fun args ->
          WrittenTypeSupport.checkedLiteral expected symbols fresh
            (C.GenericFuncRef
               (signature.id, C.checkedTypeArgs args, C.checkedType fresh)))
  in
  let checkedLiteral expected symbols typ expr =
    match (expected, typ) with
    | Some (AST.TVar wanted), AST.TVar actual
      when wanted <> actual
           && S.mem wanted globals.typeParams
           && S.mem actual globals.typeParams ->
        Error ("Expected type parameter '" ^ wanted ^ "', got '" ^ actual ^ "'")
    | _ ->
        bind
          (TraitResolution.checkType
             (C.traitCatalog (WrittenCheckingState.symbols symbols))
             globals.bounds
             (WrittenCheckingState.resolve symbols typ))
          (fun () ->
            WrittenTypeSupport.checkedLiteral expected symbols typ expr)
  in
  let literal = checkedLiteral expected symbols in
  let check = checkExpression globals locals in
  match expression with
  | WT.EVariable (_, name)
    when (not (M.mem name locals))
         && hiddenInternal globals.internalAccess [ name ]
              (match valueName globals [ name ] with
              | Some _ as found -> found
              | None -> functionName globals [ name ]) ->
      Error (internalNameError [ name ])
  | (WT.EFnName (_, name) | WT.EApply (_, WT.EFnName (_, name), _, _))
    when (not (M.mem (String.concat "." (qualifiedFnName name)) locals))
         && hiddenInternal globals.internalAccess (qualifiedFnName name)
           (match functionName globals (qualifiedFnName name) with
           | Some _ as found -> found
           | None -> valueName globals (qualifiedFnName name)) ->
      Error (internalNameError (qualifiedFnName name))
  | WT.EUnwrap (_, operand, _) ->
      WrittenUnwrapSupport.check checkExpression globals locals symbols expected
        operand
  | WT.EUnit _ -> literal AST.TUnit C.UnitLiteral
  | WT.EBool (_, value) -> literal AST.TBool (C.BoolLiteral value)
  | WT.EInt (_, (_, value)) -> literal AST.TInt (C.BigIntLiteral value)
  | WT.EInt64 (_, (_, value), suffix) when WrittenTypeSupport.isBare suffix ->
      let wanted =
        Option.map (WrittenCheckingState.resolve symbols) expected
      in
      bind (WrittenTypeSupport.bareIntegerType wanted value) (fun typ ->
          let big = Z.of_int64 value and small = Int64.to_int value in
          literal typ
            (match typ with
            | AST.TInt8 -> C.Int8Literal small
            | AST.TUInt8 -> C.UInt8Literal small
            | AST.TInt16 -> C.Int16Literal small
            | AST.TUInt16 -> C.UInt16Literal small
            | AST.TInt32 -> C.Int32Literal (Int64.to_int32 value)
            | AST.TUInt32 -> C.UInt32Literal value
            | AST.TUInt64 -> C.UInt64Literal value
            | AST.TInt128 -> C.Int128Literal big
            | AST.TUInt128 -> C.UInt128Literal big
            | AST.TInt -> C.BigIntLiteral big
            | _ -> C.Int64Literal value))
  | WT.EInt64 (_, (_, value), _) -> literal AST.TInt64 (C.Int64Literal value)
  | WT.EInt8 (_, (_, value), _) -> literal AST.TInt8 (C.Int8Literal value)
  | WT.EUInt8 (_, (_, value), _) -> literal AST.TUInt8 (C.UInt8Literal value)
  | WT.EInt16 (_, (_, value), _) -> literal AST.TInt16 (C.Int16Literal value)
  | WT.EUInt16 (_, (_, value), _) -> literal AST.TUInt16 (C.UInt16Literal value)
  | WT.EInt32 (_, (_, value), _) -> literal AST.TInt32 (C.Int32Literal value)
  | WT.EUInt32 (_, (_, value), _) -> literal AST.TUInt32 (C.UInt32Literal value)
  | WT.EUInt64 (_, (_, value), _) -> literal AST.TUInt64 (C.UInt64Literal value)
  | WT.EInt128 (_, (_, value), _) -> literal AST.TInt128 (C.Int128Literal value)
  | WT.EUInt128 (_, (_, value), _) ->
      literal AST.TUInt128 (C.UInt128Literal value)
  | WT.EFloat (range, negative, whole, fraction)
    when Option.map (WrittenCheckingState.resolve symbols) expected
         = Some (AST.TSum ("Float32", [])) -> (
      (* a bare fraction where a Float32 is wanted is that Float32 *)
      match WrittenPatternSupport.floatLiteral negative whole fraction with
      | Some value ->
          let nearest = Int32.float_of_bits (Int32.bits_of_float value) in
          let whole, fraction = ParserSupport.exactFloatParts (Float.abs nearest) in
          check symbols expected
            (ParserSupport.rootCase range "Float32" "FLOAT32"
               [ WT.EFloat (range, negative, whole, fraction) ])
      | None ->
          Error
            ("Invalid Float literal '"
            ^ (if negative then "-" else "")
            ^ whole ^ "." ^ fraction ^ "'"))
  | WT.EFloat (_, negative, whole, fraction) -> (
      match WrittenPatternSupport.floatLiteral negative whole fraction with
      | Some value -> literal AST.TFloat64 (C.FloatLiteral value)
      | None ->
          Error
            ("Invalid Float literal '"
            ^ (if negative then "-" else "")
            ^ whole ^ "." ^ fraction ^ "'"))
  | WT.EChar (_, Some (_, value), _, _) ->
      literal AST.TChar (C.CharLiteral value)
  | WT.EChar _ -> Error "Empty Char literal"
  | WT.EString (_, _, segments, _, _) ->
      let result =
        List.fold_left
          (fun result segment ->
            bind result (fun (reversed, symbols) ->
                match segment with
                | WT.StringText (_, value) ->
                    Ok (C.StringText value :: reversed, symbols)
                | WT.StringInterpolation (_, expr, _, _) ->
                    bind (check symbols None expr) (fun (typ, expr, symbols) ->
                        let isTypeParameter =
                          match WrittenCheckingState.resolve symbols typ with
                          | AST.TVar _ -> true
                          | _ -> false
                        in
                        if
                          (not isTypeParameter)
                          && Option.is_some
                               (Unification.reconcileTypes None AST.TString typ)
                        then Ok (C.StringExpr expr :: reversed, symbols)
                        else
                          (* Any other value shows through its Display impl,
                             or as inspect shows it. *)
                          let interpolate, symbols =
                            WrittenCheckingState.internFunction
                              "Darklang.Stdlib.__interpolate" symbols
                          in
                          Ok
                            ( C.StringExpr
                                (C.TypeApp
                                   ( interpolate,
                                     C.checkedTypeArgs [ typ ],
                                     NonEmptyList.singleton expr ))
                              :: reversed,
                              symbols ))))
          (Ok ([], symbols))
          segments
      in
      bind result (fun (reversed, symbols) ->
          let expr =
            match List.rev reversed with
            | [] -> C.StringLiteral ""
            | [ C.StringText text ] -> C.StringLiteral text
            | parts -> C.InterpolatedString parts
          in
          checkedLiteral expected symbols AST.TString expr)
  | WT.EVariable (_, name) -> (
      let value =
        match M.find_opt name locals with
        | Some _ as found -> found
        | None -> resolveValue globals [ name ]
      in
      match value with
      | Some (typ, id) -> checkedLiteral expected symbols typ (C.Local id)
      | None -> (
          match resolveFunction globals [ name ] with
          | Some signature -> functionValue signature symbols
          | None when globals.checked || not (S.mem name globals.freeNames) ->
              Error ("Unbound local variable '" ^ name ^ "'")
          | None -> (
              let message = C.StringLiteral (unboundVariable name) in
              match expected with
              | Some wanted ->
                  let raise, symbols = raiseAt wanted message symbols in
                  checkedLiteral expected symbols wanted raise
              | None ->
                  checkedLiteral expected symbols AST.TNever
                    (C.RuntimeError (unboundVariable name)))))
  | WT.ELambda (range, patterns, body, keyword, arrow) ->
      WrittenLambdaSupport.check checkExpression globals locals symbols expected
        range patterns body keyword arrow
  | WT.EFnName (_, name) -> (
      let spelling = String.concat "." (qualifiedFnName name) in
      match M.find_opt spelling locals with
      | Some (typ, id) -> checkedLiteral expected symbols typ (C.Local id)
      | None -> (
          match spelling with
          | "Builtin.testNan" | "Builtin.testNan_v0" ->
              literal AST.TFloat64
                (C.FloatLiteral (Int64.float_of_bits 0xfff8000000000000L))
          | "Builtin.testInfinity" | "Builtin.testInfinity_v0" ->
              literal AST.TFloat64 (C.FloatLiteral infinity)
          | "Builtin.blobEmpty" -> literal AST.TBlob (C.BlobLiteral "")
          | _ -> (
              match resolveFunction globals (qualifiedFnName name) with
              | Some signature -> functionValue signature symbols
              | None -> (
                  match resolveValue globals (qualifiedFnName name) with
                  | Some (typ, id) ->
                      checkedLiteral expected symbols typ (C.Local id)
                  | None ->
                      Error ("Unknown function or value '" ^ spelling ^ "'")))))
  | WT.EApply (range, WT.EFnName (nameRange, name), typeArgs, args)
    when name.modules = [] && M.mem name.fn.name locals ->
      check symbols expected
        (WT.EApply
           (range, WT.EVariable (nameRange, name.fn.name), typeArgs, args))
  | WT.EApply (range, WT.EFnName (_, name), [], [ argument ])
    when List.mem (qualifiedFnName name)
           [ [ "Builtin"; "negate" ]; [ "Builtin"; "bitwiseNot" ] ] ->
      bind (check symbols None argument) (fun (typ, _, checkedSymbols) ->
          let traitName, methodName =
            if name.WT.fn.WT.name = "negate" then
              ("Darklang.Stdlib.Negate", "negate")
            else ("Darklang.Stdlib.BitwiseNot", "bitwiseNot")
          in
          let integer =
            List.mem typ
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
          let fast = integer || (methodName = "negate" && typ = AST.TFloat64) in
          let custom =
            match typ with
            | AST.TRecord _ | AST.TSum _ | AST.TList _ | AST.TDict _
            | AST.TTuple _ | AST.TStream _ | AST.TFunction _ ->
                true
            | _ -> false
          in
          let use =
            (not fast) && typ <> AST.TNever
            && (custom
               || WrittenTraitSupport.proofAvailable globals
                    (WrittenCheckingState.symbols checkedSymbols)
                    traitName typ)
          in
          if
            use
            && Option.is_some
                 (resolveFunction globals
                    (String.split_on_char '.' (traitName ^ "." ^ methodName)))
          then
            WrittenCallSupport.checkNamed checkExpression checkedLiteral globals
              locals symbols expected range
              (WrittenTraitSupport.namedMethod range traitName methodName)
              [] [ argument ]
          else
            WrittenApplicationSupport.builtin checkExpression checkedLiteral
              globals locals symbols expected name.WT.fn.WT.name [] [ argument ])
  | WT.EApply (range, WT.EFnName (nameRange, name), [], [ left; right ])
    when match qualifiedFnName name with
         | [ "Builtin"; fn ] ->
             Option.is_some (WrittenOperatorSupport.builtinInfix fn)
         | _ -> false -> (
      match WrittenOperatorSupport.builtinInfix name.fn.name with
      | Some infix ->
          check symbols expected
            (WT.EInfix (range, (nameRange, infix), left, right))
      | None -> Crash.crash "Builtin operator has no infix")
  | WT.EApply (_, WT.EFnName (_, name), typeArgs, args)
    when match qualifiedFnName name with
         | [ "Builtin"; fn ] -> List.mem fn WrittenApplicationSupport.names
         | _ -> false ->
      WrittenApplicationSupport.builtin checkExpression checkedLiteral globals
        locals symbols expected name.fn.name typeArgs args
  | WT.EApply (range, WT.EFnName (_, name), typeArgs, args)
    when Option.is_some (resolveFunction globals (qualifiedFnName name)) ->
      WrittenCallSupport.checkNamed checkExpression checkedLiteral globals
        locals symbols expected range name typeArgs args
  | WT.EApply
      ( range,
        (WT.ERecordFieldAccess (_, record, (_, methodName), _) as target),
        typeArgs,
        args ) -> (
      match
        WrittenRecordSupport.access checkExpression checkedLiteral globals
          locals symbols None record methodName
      with
      | Ok _ ->
          WrittenApplicationSupport.indirect checkExpression checkedLiteral
            globals locals symbols expected range target typeArgs args
      | Error original ->
          bind (check symbols None record) (fun (typ, _, checkedSymbols) ->
              bind
                (WrittenTraitSupport.receiverMethod globals
                   (WrittenCheckingState.symbols checkedSymbols)
                   typ methodName)
                (function
                  | None -> Error original
                  | Some traitName ->
                      WrittenCallSupport.checkNamed checkExpression
                        checkedLiteral globals locals symbols expected range
                        (WrittenTraitSupport.namedMethod range traitName
                           methodName)
                        typeArgs (record :: args))))
  | WT.EApply (_, WT.EVariable (_, name), _, _)
    when (not (M.mem name locals))
         && Option.is_none (resolveValue globals [ name ])
         && Option.is_none (resolveFunction globals [ name ]) ->
      (* a call of a name darkc can't find may be a fn it lacks *)
      Error ("Unknown function '" ^ name ^ "'")
  | WT.EApply (range, target, typeArgs, args) ->
      WrittenApplicationSupport.indirect checkExpression checkedLiteral globals
        locals symbols expected range target typeArgs args
  | WT.EEnum (_, name, (_, caseName), fields, _) ->
      WrittenConstructorSupport.check checkExpression checkedLiteral globals
        locals symbols expected name caseName fields
  | WT.ERecord (_, name, fields, _, _) ->
      WrittenRecordSupport.record checkExpression checkedLiteral globals locals
        symbols expected name fields
  | WT.ERecordFieldAccess (range, record, (_, name), _) -> (
      match
        WrittenRecordSupport.access checkExpression checkedLiteral globals
          locals symbols None record name
      with
      | Ok (typ, value, symbols) -> checkedLiteral expected symbols typ value
      | Error original ->
          bind (check symbols None record) (fun (typ, _, checkedSymbols) ->
              bind
                (WrittenTraitSupport.receiverMethod globals
                   (WrittenCheckingState.symbols checkedSymbols)
                   typ name)
                (function
                  | None -> Error original
                  | Some traitName ->
                      WrittenCallSupport.checkNamed ~receiverValue:true
                        checkExpression checkedLiteral globals locals symbols
                        expected range
                        (WrittenTraitSupport.namedMethod range traitName name)
                        [] [ record ])))
  | WT.ERecordUpdate (_, record, updates, _, _, _) ->
      WrittenRecordSupport.update checkExpression checkedLiteral globals locals
        symbols expected record updates
  | WT.EMatch (_, scrutinee, cases, _, _) ->
      WrittenCollectionSupport.matchExpression checkExpression checkedLiteral
        globals locals symbols expected scrutinee cases
  | WT.ETuple (_, first, _, second, rest, _, _) ->
      WrittenCollectionSupport.tuple checkExpression checkedLiteral globals
        locals symbols expected
        (first :: second :: List.map snd rest)
  | WT.EList (range, contents, _, _) ->
      WrittenCollectionSupport.list checkExpression checkedLiteral globals
        locals symbols expected range contents
  | WT.EDict (_, entries, _, _, _) ->
      WrittenCollectionSupport.dict checkExpression checkedLiteral globals
        locals symbols expected entries
  | WT.EPipe (range, first, segments) ->
      check symbols expected (WrittenPipeSupport.lower range first segments)
  | WT.EIf (_, condition, yes, no, _, _, _) ->
      let conditionFailure actual value =
        showing
          ("A condition must be a Bool, but got " ^ withArticle actual ^ " (")
          actual value ")"
      in
      bind
        (defer globals check symbols AST.TBool condition
           (check symbols (Some AST.TBool) condition)
           conditionFailure) (fun (_, condition, symbols) ->
          (* The else branch's type names inference variables made while
             checking it, so the then branch goes on from that state: from
             the earlier one its fresh variables would reuse those names. *)
          let thenResult =
            match (check symbols expected yes, expected, no) with
            | Error _, None, Some fallback ->
                bind (check symbols None fallback) (fun (typ, _, symbols) ->
                    check symbols (Some typ) yes)
            | Ok (typ, _, _), None, Some fallback
              when Unification.containsTVar typ ->
                bind (check symbols None fallback) (fun (typ, _, symbols) ->
                    check symbols (Some typ) yes)
            | result, _, _ -> result
          in
          bind thenResult (fun (thenType, yes, symbols) ->
              let elseResult =
                match no with
                | Some no ->
                    let branchLocals =
                      match expected with
                      | Some (AST.TInferenceVar (_, name))
                        when thenType <> AST.TNever ->
                          let substitution = M.singleton name thenType in
                          M.map
                            (fun (typ, binding) ->
                              (Types.applySubst substitution typ, binding))
                            locals
                      | _ -> locals
                    in
                    checkExpression globals branchLocals symbols
                      (if thenType = AST.TNever then expected else Some thenType)
                      no
                | None ->
                    checkedLiteral (Some thenType) symbols AST.TUnit
                      C.UnitLiteral
              in
              bind elseResult (fun (elseType, no, symbols) ->
                  match Unification.reconcileTypes None thenType elseType with
                  | Some typ ->
                      checkedLiteral expected symbols typ
                        (C.If (condition, yes, no))
                  | None ->
                      Error
                        ("Conditional branches have incompatible types: "
                        ^ StructuralFormat.semanticType thenType
                        ^ " and "
                        ^ StructuralFormat.semanticType elseType))))
  | WT.ELet (range, pattern, value, body, _, _) ->
      WrittenLetSupport.check checkExpression globals locals symbols expected
        range pattern value body
  | WT.EStatement (_, first, next) ->
      bind (check symbols (Some AST.TUnit) first) (fun (_, first, symbols) ->
          map
            (fun (typ, next, symbols) ->
              (typ, C.Sequence (first, next), symbols))
            (check symbols expected next))
  | WT.EInfix (_, (_, infix), left, right) ->
      WrittenOperatorSupport.check checkExpression checkedLiteral globals locals
        symbols expected infix left right
  | WT.EError _ ->
      Error "Expression requires source name resolution and type checking"
