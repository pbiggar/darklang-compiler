(* Continuation inference and local recursive bindings from WrittenLetSupport.ml. *)
[@@@warning "-4"]

module WT = WrittenTypes
module C = CheckedAST
open! C
open! Tokenizer
open! AST
module M = StringOrder.Map
open! WrittenTypeSupport

let bind = Result.bind
let map = Result.map

let orElse first fallback =
  match first with Some _ -> first | None -> fallback ()

let check checkExpression (globals : globals) locals symbols expected
    (range : WT.range) pattern value body =
  let check = checkExpression globals locals in
  let callsBinding name = function
    | WT.EVariable (_, called) -> called = name
    | WT.EFnName (_, called) -> qualifiedFnName called = [ name ]
    | _ -> false
  in
  let rec inferredUsageType name = function
    | WT.EApply (_, target, [], arguments) when callsBinding name target -> (
        match
          ResultList.traverse
            (fun argument ->
              map (fun (typ, _, _) -> typ) (check symbols None argument))
            arguments
        with
        | Error _ -> None
        | Ok types ->
            let name =
              "t$let_lambda_return_"
              ^ string_of_int range.start.row
              ^ "_"
              ^ string_of_int range.start.column
            in
            Some (AST.TFunction (types, AST.TInferenceVar (name, name))))
    | WT.EApply (_, WT.EFnName (_, functionName), _, arguments) -> (
        match resolveFunction globals (qualifiedFnName functionName) with
        | Some signature
          when List.length arguments = List.length signature.parameters ->
            let pairs = List.combine arguments signature.parameters in
            let substitutions =
              M.of_list
                (List.concat_map
                   (fun (argument, parameter) ->
                     if callsBinding name argument then []
                     else
                       match check symbols None argument with
                       | Ok (actual, _, _) ->
                           Result.value
                             (Unification.matchTypes parameter actual)
                             ~default:[]
                       | Error _ -> [])
                   pairs)
            in
            List.find_map
              (fun (argument, parameter) ->
                if callsBinding name argument then
                  Some (Types.applyTypeArguments substitutions parameter)
                else inferredUsageType name argument)
              pairs
        | _ -> List.find_map (inferredUsageType name) arguments)
    | WT.EInfix (_, _, left, right) ->
        orElse (inferredUsageType name left) (fun () ->
            inferredUsageType name right)
    | WT.EPipe (pipeRange, source, segments) ->
        inferredUsageType name
          (WrittenPipeSupport.lower pipeRange source segments)
    | WT.ELet (_, _, bound, next, _, _) | WT.EStatement (_, bound, next) ->
        orElse (inferredUsageType name bound) (fun () ->
            inferredUsageType name next)
    | WT.EIf (_, condition, yes, no, _, _, _) ->
        orElse
          (orElse (inferredUsageType name condition) (fun () ->
               inferredUsageType name yes))
          (fun () -> Option.bind no (inferredUsageType name))
    | WT.EUnwrap (_, record, _) | WT.ERecordFieldAccess (_, record, _, _) ->
        inferredUsageType name record
    | _ -> None
  in
  let valueExpected =
    match (pattern, value) with
    | WT.LPVariable (_, name), (WT.ELambda _ | WT.EEnum _) ->
        inferredUsageType name body
    | _ -> None
  in
  let rec matchBinds name = function
    | WT.MPVariable (_, bound) -> name = bound
    | WT.MPEnum (_, _, fields) | WT.MPOr (_, fields) ->
        List.exists (matchBinds name) fields
    | WT.MPTuple (_, first, _, second, rest, _, _) ->
        List.exists (matchBinds name) (first :: second :: List.map snd rest)
    | WT.MPList (_, elements, _, _) ->
        List.exists (fun (pattern, _) -> matchBinds name pattern) elements
    | WT.MPListCons (_, head, tail, _) ->
        matchBinds name head || matchBinds name tail
    | WT.MPAs (_, pattern, (_, bound)) ->
        name = bound || matchBinds name pattern
    | WT.MPRecord (_, fields) ->
        List.exists (fun (_, pattern) -> matchBinds name pattern) fields
    | _ -> false
  in
  let rec letBinds name = function
    | WT.LPVariable (_, bound) -> name = bound
    | WT.LPTuple (_, first, _, second, rest, _, _) ->
        List.exists (letBinds name) (first :: second :: List.map snd rest)
    | WT.LPUnit _ | WT.LPWildcard _ -> false
  in
  (* Visit every expression container so a recursive reference is registered
     before checking the lambda body. Bindings only shadow their own scope. *)
  let rec referencesSelf name = function
    | (WT.EVariable _ | WT.EFnName _) as reference ->
        callsBinding name reference
    | WT.EApply (_, target, _, arguments) ->
        referencesSelf name target
        || List.exists (referencesSelf name) arguments
    | WT.EInfix (_, _, left, right) | WT.EStatement (_, left, right) ->
        referencesSelf name left || referencesSelf name right
    | WT.EIf (_, condition, yes, no, _, _, _) ->
        referencesSelf name condition
        || referencesSelf name yes
        || Option.fold ~none:false ~some:(referencesSelf name) no
    | WT.EMatch (_, scrutinee, cases, _, _) ->
        referencesSelf name scrutinee
        || List.exists
             (fun arm ->
               (* Pattern bindings shadow the local function in both the guard
                  and branch body, but not in the scrutinee. *)
               (not (matchBinds name arm.WT.pat))
               && (Option.fold ~none:false
                     ~some:(fun (_, guard) -> referencesSelf name guard)
                     arm.WT.whenCondition
                  || referencesSelf name arm.WT.rhs))
             cases
    | WT.ELet (_, pattern, bound, next, _, _) ->
        referencesSelf name bound
        || ((not (letBinds name pattern)) && referencesSelf name next)
    | WT.ELambda (_, parameters, body, _, _) ->
        (not (List.exists (letBinds name) parameters))
        && referencesSelf name body
    | WT.EList (_, elements, _, _) ->
        List.exists (fun (element, _) -> referencesSelf name element) elements
    | WT.ETuple (_, first, _, second, rest, _, _) ->
        List.exists (referencesSelf name) (first :: second :: List.map snd rest)
    | WT.EUnwrap (_, record, _) | WT.ERecordFieldAccess (_, record, _, _) ->
        referencesSelf name record
    | WT.ERecord (_, _, fields, _, _) ->
        List.exists (fun (_, _, value) -> referencesSelf name value) fields
    | WT.EDict (_, entries, _, _, _) ->
        List.exists
          (fun (_, key, _, value) ->
            referencesSelf name key || referencesSelf name value)
          entries
    | WT.ERecordUpdate (_, record, updates, _, _, _) ->
        referencesSelf name record
        || List.exists (fun (_, _, value) -> referencesSelf name value) updates
    | WT.EEnum (_, _, _, fields, _) -> List.exists (referencesSelf name) fields
    | WT.EString (_, _, segments, _, _) ->
        List.exists
          (function
            | WT.StringText _ -> false
            | WT.StringInterpolation (_, value, _, _) ->
                referencesSelf name value)
          segments
    | WT.EPipe (_, source, segments) ->
        referencesSelf name source
        || List.exists
             (fun (_, segment) ->
               match segment with
               | WT.EPipeInfix (_, _, value) -> referencesSelf name value
               | WT.EPipeLambda (_, parameters, body, _, _) ->
                   (not (List.exists (letBinds name) parameters))
                   && referencesSelf name body
               | WT.EPipeEnum (_, _, _, fields, _) ->
                   List.exists (referencesSelf name) fields
               | WT.EPipeFnCall (_, called, _, arguments) ->
                   qualifiedFnName called = [ name ]
                   || List.exists (referencesSelf name) arguments
               | WT.EPipeVariableOrFnCall (_, called) -> called = name)
             segments
    | WT.EUnit _ | WT.EBool _ | WT.EInt _ | WT.EInt64 _ | WT.EInt8 _
    | WT.EUInt8 _ | WT.EInt16 _ | WT.EUInt16 _ | WT.EInt32 _ | WT.EUInt32 _
    | WT.EUInt64 _ | WT.EInt128 _ | WT.EUInt128 _ | WT.EFloat _ | WT.EChar _
    | WT.EError _ ->
        false
  in
  (* A package fn's local `let shown(loc: PackageLocation) = loc.name`
     arrives as a let-bound lambda without its annotations, and a body that
     reads a field of `loc` cannot be checked without them. When the lambda
     does not check on its own, take its parameter types from how the rest
     of the scope calls it, and check it again against those. A recursive
     one gets the same second chance. *)
  let fromUses () =
    match (pattern, value) with
    | WT.LPVariable (_, name), WT.ELambda (_, parameters, _, _, _) ->
        let provisional =
          AST.TFunction
            ( List.mapi
                (fun index _ ->
                  let name = "t$let_lambda_use_" ^ string_of_int index in
                  AST.TInferenceVar (name, name))
                parameters,
              AST.TInferenceVar
                ("t$let_lambda_use_return", "t$let_lambda_use_return") )
        in
        let provisional, provisionalSymbols =
          WrittenCheckingState.freshenType globals.typeParams provisional
            symbols
        in
        let binding, withBinding =
          WrittenCheckingState.allocateBinding name provisionalSymbols
        in
        Result.to_option
          (checkExpression globals
             (M.add name (provisional, binding) locals)
             withBinding expected body)
        |> Option.map (fun (_, _, afterBody) ->
            WrittenCheckingState.freshenType globals.typeParams
              (WrittenCheckingState.resolve afterBody provisional)
              symbols)
    | _ -> None
  in
  match (pattern, value) with
  | ( WT.LPVariable (_, name),
      WT.ELambda (_, parameters, lambdaBody, keywordFun, _) )
    when (not (M.mem name locals))
         && (not (List.exists (letBinds name) parameters))
         && keywordFun.start = keywordFun.end_
         && referencesSelf name lambdaBody
         && Option.is_some (resolveFunction globals [ name ]) ->
      Error ("Nested function name '" ^ name ^ "' is ambiguous")
  | ( WT.LPVariable (_, name),
      WT.ELambda (_, parameters, lambdaBody, keywordFun, _) )
    when (not (M.mem name locals))
         && (not (List.exists (letBinds name) parameters))
         && referencesSelf name lambdaBody -> (
      let provisional =
        match valueExpected with
        | Some typ -> typ
        | None ->
            let prefix =
              string_of_int range.start.row
              ^ "_"
              ^ string_of_int range.start.column
            in
            let types =
              List.mapi
                (fun index _ ->
                  let name =
                    "t$recursive_" ^ prefix ^ "_" ^ string_of_int index
                  in
                  AST.TInferenceVar (name, name))
                parameters
            in
            let result = "t$recursive_return_" ^ prefix in
            AST.TFunction (types, AST.TInferenceVar (result, result))
      in
      let recursive (provisional, symbols) =
        let binding, withBinding =
          WrittenCheckingState.allocateBinding name symbols
        in
        bind
          (checkExpression globals
             (M.add name (provisional, binding) locals)
             withBinding (Some provisional) value)
          (fun (valueType, _, _) ->
            (* Recursive calls initially use inference variables. Recheck with
             the inferred signature so nested generic calls retain concrete
             type arguments before specialization. *)
            bind
              (checkExpression globals
                 (M.add name (valueType, binding) locals)
                 withBinding (Some valueType) value)
              (fun (valueType, checkedValue, afterValue) ->
                map
                  (fun (bodyType, checkedBody, finalSymbols) ->
                    let ordinal =
                      WrittenCheckingState.nextBindingOrdinal symbols
                    in
                    let member = AST.recursiveMemberId ordinal in
                    let kind =
                      if keywordFun.start = keywordFun.end_ then
                        AST.NamedLocalFunctionMember
                      else AST.DirectLambdaValueMember
                    in
                    let parsed : AST.parsedRecursiveMember =
                      {
                        binding;
                        boundary = AST.scopeBoundaryId ordinal;
                        member;
                        sourceName = name;
                        kind;
                      }
                    in
                    let resolved : AST.resolvedRecursiveMember =
                      {
                        parsed;
                        group = AST.singletonRecursiveGroupId member;
                        groupIndex = 0;
                        availability = AST.SelfRecursiveMember;
                      }
                    in
                    let typed : C.recursiveMember =
                      { resolved; monomorphicType = C.checkedType valueType }
                    in
                    ( bodyType,
                      C.RecursiveLet (typed, checkedValue, checkedBody),
                      finalSymbols ))
                  (checkExpression globals
                     (M.add name (valueType, binding) locals)
                     afterValue expected body)))
      in
      match
        recursive
          (WrittenCheckingState.freshenType globals.typeParams provisional
             symbols)
      with
      | Ok _ as checked -> checked
      | Error _ as failed -> (
          match Option.map recursive (fromUses ()) with
          | Some (Ok _ as checked) -> checked
          | _ -> failed))
  | _ ->
      let checkedValue =
        match check symbols valueExpected value with
        | Ok _ as checked -> checked
        | Error _ as failed -> (
            match fromUses () with
            | Some (used, usedSymbols) -> (
                match check usedSymbols (Some used) value with
                | Ok _ as checked -> checked
                | Error _ -> failed)
            | None -> failed)
      in
      bind checkedValue (fun (valueType, checkedValue, afterValue) ->
          bind
            (WrittenPatternSupport.checkLetPattern pattern valueType afterValue)
            (fun (pattern, bindings, afterPattern) ->
              let bodyLocals =
                M.union (fun _ _ newer -> Some newer) locals bindings
              in
              map
                (fun (typ, body, symbols) ->
                  (typ, C.Let (pattern, checkedValue, body), symbols))
                (checkExpression globals bodyLocals afterPattern expected body)))
