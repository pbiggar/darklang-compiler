(* Declared full and partial applications from WrittenCallSupport.ml. *)
open WrittenTypeSupport
module WT = WrittenTypes
module C = CheckedAST
module M = StringOrder.Map

type literalChecker =
  AST.semanticType option ->
  WrittenCheckingState.t ->
  AST.semanticType ->
  C.expr ->
  (checkedExpression, string) result

let bind = Result.bind
let map = Result.map

let rec take count list =
  if count = 0 then []
  else
    match list with
    | head :: tail -> head :: take (count - 1) tail
    | [] -> Crash.crash "Function prefix exceeds its argument count"

let rec drop count list =
  if count = 0 then list
  else
    match list with
    | _ :: tail -> drop (count - 1) tail
    | [] -> Crash.crash "Function prefix exceeds its argument count"

(* Allocate every callee parameter, including parameters absent from its value
   signature. The shared state keeps partial-call variables connected to later
   uses and gives separate applications independent identities. *)
let[@warning "-4"] instantiateSignature (signature : functionSignature) symbols
    =
  if signature.typeParams = [] then (signature, symbols)
  else
    let variables, symbols =
      WrittenCheckingState.freshenType StringOrder.Set.empty
        (AST.TTuple (List.map (fun name -> AST.TVar name) signature.typeParams))
        symbols
    in
    let variables =
      match variables with
      | AST.TTuple variables -> variables
      | _ -> Crash.crash "Freshening changed the signature parameter tuple"
    in
    let substitution =
      M.of_list (List.combine signature.typeParams variables)
    in
    let apply = Types.applySubst substitution in
    let typeParams =
      List.map
        (function
          | AST.TInferenceVar (_, name) -> name
          | _ -> Crash.crash "Callee parameter was not freshened")
        variables
    in
    ( {
        signature with
        typeParams;
        parameters = List.map apply signature.parameters;
        return = apply signature.return;
        bounds =
          List.map
            (fun (name, args) -> (name, List.map apply args))
            signature.bounds;
      },
      symbols )

let makeCall id types args =
  if types = [] then C.Call (id, args)
  else C.TypeApp (id, C.checkedTypeArgs types, args)

(* `p.method` names a method with `p` bound as its first argument: a lambda
   taking the rest. *)
let buildPartial id types remaining return arguments symbols =
  let captures, symbols =
    List.fold_left
      (fun (reversed, symbols) (index, argument) ->
        let id, symbols =
          WrittenCheckingState.allocateBinding
            ("__partial_capture_" ^ string_of_int index)
            symbols
        in
        ((id, argument) :: reversed, symbols))
      ([], symbols)
      (List.mapi (fun index argument -> (index, argument)) arguments)
  in
  let captures = List.rev captures in
  let parameters, symbols =
    List.fold_left
      (fun (reversed, symbols) (index, typ) ->
        let id, symbols =
          WrittenCheckingState.allocateBinding
            ("__partial_arg_" ^ string_of_int index)
            symbols
        in
        let parameter : C.lambdaParameter =
          { C.pattern = C.LPVariable id; typ = C.checkedType typ }
        in
        ((id, parameter) :: reversed, symbols))
      ([], symbols)
      (List.mapi (fun index typ -> (index, typ)) remaining)
  in
  let parameters = List.rev parameters in
  let body =
    makeCall id types
      (NonEmptyList.fromList
         (List.map (fun (id, _) -> C.Local id) captures
         @ List.map (fun (id, _) -> C.Local id) parameters))
  in
  let lambda =
    C.Lambda
      ( NonEmptyList.fromList (List.map snd parameters),
        Some (C.checkedType return),
        body )
  in
  ( List.fold_right
      (fun (id, argument) body -> C.Let (C.LPVariable id, argument, body))
      captures lambda,
    symbols )

(* Dark has no partial application: the supplied arguments run, in order, and
   then the call raises. *)
let tooFewArguments name expected typ arguments =
  List.fold_right
    (fun argument rest -> C.Sequence (argument, rest))
    arguments
    (raiseAsFunction
       (tooFewArgumentsForFn name expected (List.length arguments))
       typ)

(* A later use can fix a partial's remaining type arguments. Concrete bounds
   are checked now; the retained TypeApp checks every bound at specialization. *)
let checkPartialBounds (globals : globals) symbols
    (signature : functionSignature) types =
  let substitution = M.of_list (List.combine signature.typeParams types) in
  List.fold_left
    (fun result (name, args) ->
      bind result (fun () ->
          let args =
            List.map
              (fun typ ->
                WrittenCheckingState.resolve symbols
                  (Types.applySubst substitution typ))
              args
          in
          let variables =
            List.fold_left
              (fun acc typ -> Types.collectTypeVarsInType typ acc)
              [] args
          in
          if List.exists Unification.isInferenceVar variables then Ok ()
          else
            TraitResolution.check
              (C.traitCatalog (WrittenCheckingState.symbols symbols))
              globals.bounds (name, args)))
    (Ok ()) signature.bounds

let[@warning "-4"] checkNamed ?(receiverValue = false) checkExpression
    checkedLiteral globals locals symbols expected range
    (name : WT.qualifiedFnIdentifier) typeArgs args =
  let check symbols expected expr =
    checkExpression globals locals symbols expected expr
  in
  match resolveFunction globals (qualifiedFnName name) with
  | None ->
      Error
        ("Unknown function '" ^ String.concat "." (qualifiedFnName name) ^ "'")
  | Some signature
    when args = [] && typeArgs <> [] && signature.parameters <> [] ->
      bind
        (ResultList.traverse
           (resolveWrittenType globals.internalAccess globals.types
              globals.modulePath globals.typeParams)
           typeArgs)
        (fun types ->
          if List.length types <> List.length signature.typeParams then
            Error "Function value type argument count mismatch"
          else
            let subst = M.of_list (List.combine signature.typeParams types) in
            let typ =
              Types.applySubst subst
                (AST.TFunction (signature.parameters, signature.return))
            in
            checkedLiteral expected symbols typ
              (C.GenericFuncRef
                 (signature.id, C.checkedTypeArgs types, C.checkedType typ)))
  | Some signature ->
      let signature, symbols = instantiateSignature signature symbols in
      let normalizedArgs =
        match (signature.parameters, args) with
        | [], [ WT.EUnit _ ] -> []
        | [ AST.TUnit ], [] -> [ WT.EUnit range ]
        | _ -> args
      in
      let isStdlibEquality =
        match qualifiedFnName name with
        | [ "Stdlib"; "equals" ] | [ "Stdlib"; "notEquals" ] -> true
        | _ -> false
      in
      let isDictKeyOperation =
        match (qualifiedFnName name, signature.parameters) with
        | "Stdlib" :: "Dict" :: _, AST.TDict (keyType, _) :: parameterType :: _
          ->
            parameterType = keyType
        | _ -> false
      in
      if
        typeArgs <> []
        && List.length typeArgs <> List.length signature.typeParams
      then
        Error
          ("Function '" ^ name.WT.fn.WT.name ^ "' expects "
          ^ string_of_int (List.length signature.typeParams)
          ^ " type arguments")
      else if List.length normalizedArgs > List.length signature.parameters then
        Error
          ("Function '" ^ name.WT.fn.WT.name ^ "' expects "
          ^ string_of_int (List.length signature.parameters)
          ^ " arguments")
      else if
        globals.checked && not receiverValue
        && List.length normalizedArgs < List.length signature.parameters
      then
        Error
          (tooFewArgumentsForFn
             (String.concat "." (qualifiedFnName name))
             (List.length signature.parameters) (List.length normalizedArgs))
      else
        let suppliedParameters =
          take (List.length normalizedArgs) signature.parameters
        and remainingParameters =
          drop (List.length normalizedArgs) signature.parameters
        in
        let applicationReturn =
          match remainingParameters with
          | [] -> signature.return
          | remaining -> AST.TFunction (remaining, signature.return)
        in
        let explicitArgs =
          ResultList.traverse
            (resolveWrittenType globals.internalAccess globals.types
               globals.modulePath globals.typeParams)
            typeArgs
        in
        let lookaheadTypeArgs, symbols =
          if signature.typeParams = [] then (None, symbols)
          else
            (* Keep the state that owns lookahead's fresh variables. Reusing
               their ordinals in the real pass aliases unrelated constraints. *)
            let pairs, symbols =
              List.fold_left
                (fun (pairs, symbols) (arg, typ) ->
                  match arg with
                  | WT.ELambda _ -> (pairs, symbols)
                  | _ -> (
                      match check symbols None arg with
                      | Ok (actual, _, symbols) ->
                          ((typ, actual) :: pairs, symbols)
                      | Error _ -> (pairs, symbols)))
                ([], symbols)
                (List.combine normalizedArgs suppliedParameters)
            in
            let inferred =
              match List.rev pairs with
              | [] -> None
              | pairs ->
                  Result.to_option
                    (Unification.inferTypeArgs signature.typeParams
                       (List.map fst pairs) (List.map snd pairs)
                       (Some applicationReturn) expected)
            in
            (inferred, symbols)
        in
        let rec checkArgs givenTypeArgs symbols reversed remaining =
          match remaining with
          | [] -> Ok (List.rev reversed, symbols)
          | (arg, parameterType) :: tail ->
              let structuralDictKey =
                isDictKeyOperation
                && List.length reversed = 1
                &&
                match reversed with
                | (AST.TDict (AST.TRecord _, _), _) :: _ -> true
                | _ -> false
              in
              let argumentExpected =
                if isStdlibEquality || structuralDictKey then None
                else if signature.typeParams = [] then Some parameterType
                else if givenTypeArgs <> [] then
                  Some
                    (Types.applySubst
                       (M.of_list
                          (List.combine signature.typeParams givenTypeArgs))
                       parameterType)
                else
                  let prefix = List.map fst (List.rev reversed) in
                  let inferredPrefix =
                    Unification.inferTypeArgs signature.typeParams
                      (take (List.length prefix) signature.parameters)
                      prefix (Some applicationReturn) expected
                  in
                  let inferred =
                    match (inferredPrefix, lookaheadTypeArgs) with
                    | Ok prefix, Some later ->
                        Some
                          (List.map2
                             (fun first second ->
                               if Unification.containsTVar first then second
                               else first)
                             prefix later)
                    | Ok prefix, None -> Some prefix
                    | Error _, Some later -> Some later
                    | Error _, None -> None
                  in
                  Option.map
                    (fun args ->
                      Types.applySubst
                        (M.of_list (List.combine signature.typeParams args))
                        parameterType)
                    inferred
              in
              let index = List.length reversed in
              let argumentGlobals =
                match
                  ( arg,
                    functionName globals (qualifiedFnName name),
                    List.nth_opt signature.parameterNames index )
                with
                | WT.ELambda _, Some fnName, Some parameter ->
                    {
                      globals with
                      lambdaParameter = Some (fnName, index, parameter);
                    }
                | _ -> globals
              in
              bind
                (checkExpression argumentGlobals locals symbols
                   argumentExpected arg) (fun (typ, arg, symbols) ->
                  checkArgs givenTypeArgs symbols ((typ, arg) :: reversed) tail)
        in
        bind explicitArgs (fun givenTypeArgs ->
            if
              givenTypeArgs <> []
              && List.length givenTypeArgs <> List.length signature.typeParams
            then
              Error
                ("Function '" ^ name.WT.fn.WT.name ^ "' expects "
                ^ string_of_int (List.length signature.typeParams)
                ^ " type arguments")
            else
              bind
                (checkArgs givenTypeArgs symbols []
                   (List.combine normalizedArgs suppliedParameters))
                (fun (checkedArgs, symbols) ->
                  let rec abortingArgument preceding = function
                    | [] -> None
                    | (AST.TNever, abort) :: _ ->
                        let prefix =
                          List.filter
                            (function C.ListLiteral [] -> false | _ -> true)
                            (List.rev preceding)
                        in
                        Some
                          (List.fold_right
                             (fun prior next -> C.Sequence (prior, next))
                             prefix abort)
                    | (_, arg) :: tail ->
                        abortingArgument (arg :: preceding) tail
                  in
                  match abortingArgument [] checkedArgs with
                  | Some abort ->
                      checkedLiteral expected symbols AST.TNever abort
                  | None ->
                      let mixedCharString =
                        match List.map fst checkedArgs with
                        | [ AST.TChar; AST.TString ]
                        | [ AST.TString; AST.TChar ] ->
                            true
                        | _ -> false
                      in
                      let inferenceTypes =
                        match List.map fst checkedArgs with
                        | first :: second :: rest
                          when isStdlibEquality
                               && structuralEqualityCompatible globals first
                                    second ->
                            first :: first :: rest
                        | (AST.TDict (keyType, _) as dictType) :: second :: rest
                          when isDictKeyOperation
                               && structuralEqualityCompatible globals keyType
                                    second ->
                            dictType :: keyType :: rest
                        | types -> types
                      in
                      let inferred =
                        if isStdlibEquality && mixedCharString then
                          Error "Cannot compare Char and String"
                        else if signature.typeParams = [] then Ok []
                        else if givenTypeArgs <> [] then Ok givenTypeArgs
                        else
                          Unification.inferTypeArgs signature.typeParams
                            suppliedParameters inferenceTypes
                            (Some applicationReturn) expected
                      in
                      let inferred =
                        bind inferred (fun types ->
                            let key =
                              match
                                ( functionName globals (qualifiedFnName name),
                                  types )
                              with
                              | Some "Darklang.Stdlib.List.dedup", [ key ] ->
                                  Some key
                              | ( Some "Darklang.Stdlib.List.uniqueBy",
                                  [ _; key ] ) ->
                                  Some key
                              | _ -> None
                            in
                            match key with
                            | None -> Ok types
                            | Some key ->
                                if
                                  WrittenTypeSupport.dictKeyAdmissibleType
                                    globals key
                                then Ok types
                                else
                                  Error
                                    ("Type "
                                    ^ StructuralFormat.semanticType key
                                    ^ " cannot be used as a Dict key"))
                      in
                      bind inferred (fun inferredTypeArgs ->
                          let inferredTypeArgs =
                            WrittenTraitSupport.inferFromBounds globals
                              signature inferredTypeArgs
                          in
                          bind
                            (if remainingParameters <> [] then
                               checkPartialBounds globals symbols signature
                                 inferredTypeArgs
                             else
                               WrittenTraitSupport.checkSignatureBounds globals
                                 (WrittenCheckingState.symbols symbols)
                                 signature inferredTypeArgs)
                            (fun () ->
                              let substitution =
                                M.of_list
                                  (List.combine signature.typeParams
                                     inferredTypeArgs)
                              in
                              let parameterTypes =
                                List.map
                                  (Types.applySubst substitution)
                                  suppliedParameters
                              and returnType =
                                Types.applySubst substitution applicationReturn
                              in
                              let pairs =
                                List.mapi
                                  (fun index pair -> (index, pair))
                                  (List.combine checkedArgs parameterTypes)
                              in
                              let mismatch =
                                List.find_opt
                                  (fun (index, ((typ, _), parameterType)) ->
                                    (not
                                       (((isStdlibEquality && index = 1)
                                        || (isDictKeyOperation && index = 1))
                                       && structuralEqualityCompatible globals
                                            parameterType typ))
                                    && Option.is_none
                                         (Unification.reconcileTypes None
                                            parameterType typ))
                                  pairs
                              in
                              match mismatch with
                              | Some (_, ((actual, _), wanted)) ->
                                  Error
                                    ("Function argument type mismatch: \
                                      expected "
                                    ^ StructuralFormat.semanticType wanted
                                    ^ ", got "
                                    ^ StructuralFormat.semanticType actual)
                              | None ->
                                  let converted =
                                    List.fold_left
                                      (fun state
                                           ( index,
                                             ((actualType, value), targetType)
                                           ) ->
                                        bind state (fun (reversed, symbols) ->
                                            if
                                              index = 1
                                              && (isStdlibEquality
                                                || isDictKeyOperation)
                                              && Option.is_none
                                                   (Unification.reconcileTypes
                                                      None targetType actualType)
                                              && structuralEqualityCompatible
                                                   globals targetType actualType
                                            then
                                              map
                                                (fun (value, symbols) ->
                                                  (value :: reversed, symbols))
                                                (convertStructuralRecord globals
                                                   targetType actualType value
                                                   symbols)
                                            else
                                              map
                                                (fun symbols ->
                                                  (value :: reversed, symbols))
                                                (WrittenCheckingState.constrain
                                                   targetType actualType symbols)))
                                      (Ok ([], symbols))
                                      pairs
                                  in
                                  bind converted (fun (reversed, symbols) ->
                                      let args =
                                        match List.rev reversed with
                                        | [] ->
                                            NonEmptyList.singleton C.UnitLiteral
                                        | args -> NonEmptyList.fromList args
                                      in
                                      let target =
                                        match signature.traitMethod with
                                        | None ->
                                            Ok (signature.id, inferredTypeArgs)
                                        | Some (traitName, methodName) -> (
                                            match
                                              M.find_opt traitName
                                                globals.traits
                                            with
                                            | None ->
                                                Crash.crash
                                                  "Missing predeclared trait \
                                                   signature"
                                            | Some trait_ ->
                                                let traitArgs =
                                                  take
                                                    (List.length
                                                       trait_.traitParams)
                                                    inferredTypeArgs
                                                in
                                                if remainingParameters <> []
                                                then
                                                  Ok
                                                    ( signature.id,
                                                      inferredTypeArgs )
                                                else if
                                                  List.exists
                                                    Unification.containsTVar
                                                    traitArgs
                                                then
                                                  bind
                                                    (TraitResolution.check
                                                       (C.traitCatalog
                                                          (WrittenCheckingState
                                                           .symbols symbols))
                                                       globals.bounds
                                                       (traitName, traitArgs))
                                                    (fun () ->
                                                      Ok
                                                        ( signature.id,
                                                          inferredTypeArgs ))
                                                else
                                                  WrittenTraitSupport.selectCall
                                                    (WrittenCheckingState
                                                     .symbols symbols)
                                                    traitName methodName
                                                    inferredTypeArgs)
                                      in
                                      bind target (fun (id, typeArgs) ->
                                          let call, symbols =
                                            match remainingParameters with
                                            | [] ->
                                                ( makeCall id typeArgs args,
                                                  symbols )
                                            | remaining when receiverValue ->
                                                buildPartial id typeArgs
                                                  (List.map
                                                     (Types.applySubst
                                                        substitution)
                                                     remaining)
                                                  (Types.applySubst substitution
                                                     signature.return)
                                                  (NonEmptyList.toList args)
                                                  symbols
                                            | _ ->
                                                ( tooFewArguments
                                                    (Option.value
                                                       (functionName globals
                                                          (qualifiedFnName name))
                                                       ~default:
                                                         (String.concat "."
                                                            (qualifiedFnName
                                                               name)))
                                                    (List.length
                                                       signature.parameters)
                                                    (Types.applySubst
                                                       substitution
                                                       applicationReturn)
                                                    (NonEmptyList.toList args),
                                                  symbols )
                                          in
                                          checkedLiteral expected symbols
                                            returnType call))))))
