(* Binding, match-pattern checking, and exhaustiveness from WrittenPatternSupport.ml. *)
open WrittenTypeSupport
module WT = WrittenTypes
module C = CheckedAST
module M = StringOrder.Map
module S = StringOrder.Set

let bind = Result.bind
let map = Result.map

let floatLiteral negative whole fraction =
  let text = (if negative then "-" else "") ^ whole ^ "." ^ fraction in
  let length = String.length text in
  let whitespace = function
    | '\t' | '\n' | '\011' | '\012' | '\r' | ' ' -> true
    | _ -> false
  in
  let rec spaces index =
    if index < length && whitespace text.[index] then spaces (index + 1)
    else index
  in
  let sign index =
    if index < length && (text.[index] = '+' || text.[index] = '-') then
      index + 1
    else index
  in
  let rec digits index =
    if index < length && text.[index] >= '0' && text.[index] <= '9' then
      digits (index + 1)
    else index
  in
  let first = sign (spaces 0) in
  let afterWhole = digits first in
  let afterFraction =
    if afterWhole < length && text.[afterWhole] = '.' then
      digits (afterWhole + 1)
    else afterWhole
  in
  let hasDigits = afterWhole > first || afterFraction > afterWhole + 1 in
  let afterExponent =
    if
      afterFraction < length
      && (text.[afterFraction] = 'e' || text.[afterFraction] = 'E')
    then
      let firstDigit = sign (afterFraction + 1) in
      let lastDigit = digits firstDigit in
      if lastDigit = firstDigit then None else Some lastDigit
    else Some afterFraction
  in
  match afterExponent with
  | Some index when hasDigits && spaces index = length ->
      float_of_string_opt (String.trim text)
  | _ -> None

let rec checkLetPattern pattern typ symbols =
  match pattern with
  | WT.LPUnit _ ->
      map
        (fun () -> (C.LPUnit, M.empty, symbols))
        (requireType (Some AST.TUnit) typ)
  | WT.LPWildcard _ -> Ok (C.LPWildcard, M.empty, symbols)
  | WT.LPVariable (_, name) ->
      let id, symbols = WrittenCheckingState.allocateBinding name symbols in
      Ok (C.LPVariable id, M.singleton name (typ, id), symbols)
  | WT.LPTuple (_, first, _, second, rest, _, _) -> (
      let patterns = first :: second :: List.map snd rest in
      (* A parameter of an unannotated lambda, the form a package fn's local
         `let f(x: T) = ...` arrives in, has no type yet: the tuple pattern
         gives it one, with an unknown per element. *)
      let typ, symbols =
        match WrittenCheckingState.resolve symbols typ with
        | (AST.TVar _ | AST.TInferenceVar _) as unknown -> (
            let elements, fresh =
              WrittenCheckingState.freshenType S.empty
                (AST.TTuple
                   (List.mapi
                      (fun index _ ->
                        let name = "t$tuple_element_" ^ string_of_int index in
                        AST.TInferenceVar (name, name))
                      patterns))
                symbols
            in
            match WrittenCheckingState.constrain unknown elements fresh with
            | Ok constrained ->
                (WrittenCheckingState.resolve constrained unknown, constrained)
            | Error _ -> (unknown, symbols))
        | resolved -> (resolved, symbols)
      in
      match typ with
      | AST.TTuple types when List.length patterns = List.length types ->
          let result =
            List.fold_left
              (fun result (item, typ) ->
                bind result (fun (checked, locals, symbols) ->
                    bind (checkLetPattern item typ symbols)
                      (fun (item, itemLocals, symbols) ->
                        match
                          List.find_opt
                            (fun name -> M.mem name locals)
                            (List.map fst (M.bindings itemLocals))
                        with
                        | Some name ->
                            Error
                              ("Duplicate binding '" ^ name
                             ^ "' in tuple pattern")
                        | None ->
                            Ok
                              ( item :: checked,
                                M.fold M.add itemLocals locals,
                                symbols ))))
              (Ok ([], M.empty, symbols))
              (List.combine patterns types)
          in
          bind result (fun (reversed, locals, symbols) ->
              match List.rev reversed with
              | first :: second :: rest ->
                  Ok (C.LPTuple (first, second, rest), locals, symbols)
              | _ -> Error "Tuple pattern requires at least two elements")
      | _ -> Error "Tuple pattern does not match the value type")
[@@warning "-4"]

let mergePatternBindings left right =
  match
    List.find_opt
      (fun name -> M.mem name left)
      (List.map fst (M.bindings right))
  with
  | Some name -> Error ("Duplicate binding '" ^ name ^ "' in match pattern")
  | None -> Ok (M.fold M.add right left)

let[@warning "-4"] rec checkMatchPattern ?(coverage = false) globals symbols
    prebound expected pattern =
  let literal typ result =
    map (fun () -> (result, M.empty, symbols)) (requireType (Some typ) expected)
  in
  let rec children symbols bindings reversed remaining =
    match remaining with
    | [] -> Ok (List.rev reversed, bindings, symbols)
    | (child, typ) :: tail ->
        bind (checkMatchPattern ~coverage globals symbols prebound typ child)
          (fun (child, childBindings, symbols) ->
            bind (mergePatternBindings bindings childBindings) (fun bindings ->
                children symbols bindings (child :: reversed) tail))
  in
  match pattern with
  | WT.MPVariable (_, "_") -> Ok (C.PWildcard, M.empty, symbols)
  | WT.MPVariable (_, name) ->
      let idResult =
        match prebound with
        | Some bindings -> (
            match M.find_opt name bindings with
            | Some (typ, id)
              when Option.is_some (Unification.reconcileTypes None typ expected)
              ->
                Ok (id, symbols)
            | Some _ ->
                Error
                  ("Or-pattern binding '" ^ name ^ "' has inconsistent types")
            | None ->
                Error
                  ("Or-pattern binding '" ^ name
                 ^ "' is missing in another branch"))
        | None -> Ok (WrittenCheckingState.allocateBinding name symbols)
      in
      map
        (fun (id, symbols) ->
          let bindingType =
            Option.value
              (Option.bind prebound (fun bindings ->
                   Option.bind (M.find_opt name bindings) (fun (typ, _) ->
                       Unification.reconcileTypes None typ expected)))
              ~default:expected
          in
          (C.PVariable id, M.singleton name (bindingType, id), symbols))
        idResult
  | WT.MPUnit _ -> literal AST.TUnit C.PUnit
  | WT.MPBool (_, value) -> literal AST.TBool (C.PBool value)
  | WT.MPInt (_, (_, value)) -> literal AST.TInt (C.PBigInt value)
  | WT.MPInt64 (_, (_, value), suffix) when isBare suffix ->
      bind
        (bareIntegerType
           (Some (WrittenCheckingState.resolve symbols expected))
           value)
        (fun typ ->
          let big = Z.of_int64 value and small = Int64.to_int value in
          literal typ
            (match typ with
            | AST.TInt8 -> C.PInt8Literal small
            | AST.TUInt8 -> C.PUInt8Literal small
            | AST.TInt16 -> C.PInt16Literal small
            | AST.TUInt16 -> C.PUInt16Literal small
            | AST.TInt32 -> C.PInt32Literal (Int64.to_int32 value)
            | AST.TUInt32 -> C.PUInt32Literal value
            | AST.TUInt64 -> C.PUInt64Literal value
            | AST.TInt128 -> C.PInt128Literal big
            | AST.TUInt128 -> C.PUInt128Literal big
            | AST.TInt -> C.PBigInt big
            | _ -> C.PInt64 value))
  | WT.MPInt64 (_, (_, value), _) -> literal AST.TInt64 (C.PInt64 value)
  | WT.MPInt8 (_, (_, value), _) -> literal AST.TInt8 (C.PInt8Literal value)
  | WT.MPUInt8 (_, (_, value), _) -> literal AST.TUInt8 (C.PUInt8Literal value)
  | WT.MPInt16 (_, (_, value), _) -> literal AST.TInt16 (C.PInt16Literal value)
  | WT.MPUInt16 (_, (_, value), _) ->
      literal AST.TUInt16 (C.PUInt16Literal value)
  | WT.MPInt32 (_, (_, value), _) -> literal AST.TInt32 (C.PInt32Literal value)
  | WT.MPUInt32 (_, (_, value), _) ->
      literal AST.TUInt32 (C.PUInt32Literal value)
  | WT.MPUInt64 (_, (_, value), _) ->
      literal AST.TUInt64 (C.PUInt64Literal value)
  | WT.MPInt128 (_, (_, value), _) ->
      literal AST.TInt128 (C.PInt128Literal value)
  | WT.MPUInt128 (_, (_, value), _) ->
      literal AST.TUInt128 (C.PUInt128Literal value)
  | WT.MPString (_, contents, _, _) ->
      literal AST.TString (C.PString (Option.fold ~none:"" ~some:snd contents))
  | WT.MPChar (_, contents, _, _) ->
      literal AST.TChar (C.PChar (Option.fold ~none:"" ~some:snd contents))
  | WT.MPFloat (range, negative, whole, fraction)
    when WrittenCheckingState.resolve symbols expected
         = AST.TSum ("Float32", []) -> (
      (* a bare fraction where a Float32 is matched is that Float32 *)
      match floatLiteral negative whole fraction with
      | Some value ->
          let nearest = Int32.float_of_bits (Int32.bits_of_float value) in
          let whole, fraction = ParserSupport.exactFloatParts (Float.abs nearest) in
          checkMatchPattern ~coverage globals symbols prebound expected
            (WT.MPEnum
               ( range,
                 (range, "FLOAT32"),
                 [ WT.MPFloat (range, negative, whole, fraction) ] ))
      | None ->
          Error
            ("Invalid Float pattern '"
            ^ (if negative then "-" else "")
            ^ whole ^ "." ^ fraction ^ "'"))
  | WT.MPFloat (_, negative, whole, fraction) -> (
      match floatLiteral negative whole fraction with
      | Some value -> literal AST.TFloat64 (C.PFloat value)
      | None ->
          Error
            ("Invalid Float pattern '"
            ^ (if negative then "-" else "")
            ^ whole ^ "." ^ fraction ^ "'"))
  | WT.MPTuple (_, first, _, second, rest, _, _) -> (
      let patterns = first :: second :: List.map snd rest in
      let types =
        match expected with
        | AST.TTuple types when List.length patterns = List.length types ->
            Some types
        | AST.TVar name ->
            Some
              (List.mapi
                 (fun index _ ->
                   AST.TVar ("__tuple_elem_" ^ name ^ "_" ^ string_of_int index))
                 patterns)
        | AST.TInferenceVar (_, identity) ->
            Some
              (List.mapi
                 (fun index _ ->
                   let name = "tuple_element_" ^ string_of_int index in
                   AST.TInferenceVar (name, identity ^ "/" ^ name))
                 patterns)
        | _ -> None
      in
      match types with
      | Some types ->
          map
            (fun (patterns, bindings, symbols) ->
              (C.PTuple patterns, bindings, symbols))
            (children symbols M.empty [] (List.combine patterns types))
      | None -> Error "Tuple pattern does not match the scrutinee type")
  | WT.MPList (_, contents, _, _) -> (
      let elementType =
        match expected with
        | AST.TList typ -> Some typ
        | AST.TVar name -> Some (AST.TVar ("__list_elem_" ^ name))
        | AST.TInferenceVar (_, identity) ->
            Some
              (AST.TInferenceVar ("list_element", identity ^ "/list_element"))
        | _ -> None
      in
      match elementType with
      | Some typ ->
          map
            (fun (patterns, bindings, symbols) ->
              (C.PList patterns, bindings, symbols))
            (children symbols M.empty []
               (List.map (fun (item, _) -> (item, typ)) contents))
      | None -> Error "List pattern requires a list scrutinee")
  | WT.MPListCons (_, head, tail, _) -> (
      let elementType =
        match expected with
        | AST.TList typ -> Some typ
        | AST.TVar name -> Some (AST.TVar ("__list_elem_" ^ name))
        | AST.TInferenceVar (_, identity) ->
            Some
              (AST.TInferenceVar ("list_element", identity ^ "/list_element"))
        | _ -> None
      in
      match elementType with
      | Some typ ->
          bind (checkMatchPattern ~coverage globals symbols prebound typ head)
            (fun (head, headBindings, symbols) ->
              bind
                (checkMatchPattern ~coverage globals symbols prebound (AST.TList typ) tail)
                (fun (tail, tailBindings, symbols) ->
                  map
                    (fun bindings ->
                      (C.PListCons ([ head ], tail), bindings, symbols))
                    (mergePatternBindings headBindings tailBindings)))
      | None -> Error "List cons pattern requires a list scrutinee")
  | WT.MPEnum (_, (_, caseName), fields) -> (
      match expected with
      | AST.TSum (canonical, args) -> (
          match M.find_opt canonical globals.types with
          | None -> Error ("Unknown enum type '" ^ canonical ^ "'")
          | Some entry -> (
              match entry.definition with
              | WT.TDEnum cases -> (
                  match
                    List.find_opt
                      (fun (_, (_, (item : WT.enumCaseSyntax))) ->
                        snd item.WT.name = caseName)
                      (List.mapi (fun index value -> (index, value)) cases)
                  with
                  | None ->
                      Error
                        ("Unknown constructor '" ^ canonical ^ "." ^ caseName
                       ^ "' in pattern")
                  | Some (_, (_, item))
                    when List.length fields <> List.length item.WT.fields ->
                      Error
                        ("Constructor pattern '" ^ canonical ^ "." ^ caseName
                       ^ "' has wrong field count")
                  | Some (ordinal, (_, item)) ->
                      let substitution =
                        M.of_list (List.combine entry.params args)
                      in
                      bind
                        (ResultList.traverse
                           (fun (field : WT.enumFieldSyntax) ->
                             map
                               (Types.applySubst substitution)
                               (resolveWrittenType globals.internalAccess
                                  globals.types entry.path
                                  (S.of_list entry.params) field.WT.typ))
                           item.WT.fields)
                        (fun types ->
                          map
                            (fun (fields, bindings, symbols) ->
                              let tag =
                                caseTag globals.collidingCases globals.types canonical
                                  caseName ordinal
                              in
                              let id, symbols =
                                WrittenCheckingState.internConstructor canonical
                                  caseName tag symbols
                              in
                              (C.PConstructor (id, fields), bindings, symbols))
                            (children symbols M.empty []
                               (List.combine fields types))))
              | _ -> Error ("Type '" ^ canonical ^ "' is not an enum")))
      | _ -> Error "Constructor pattern requires an enum scrutinee")
  | WT.MPOr (_, alternatives) -> (
      match alternatives with
      | [] -> Error "Or-pattern requires at least one alternative"
      | first :: rest ->
          bind (checkMatchPattern ~coverage globals symbols prebound expected first)
            (fun (firstPattern, bindings, symbols) ->
              let result =
                List.fold_left
                  (fun result alternative ->
                    bind result (fun (reversed, commonBindings, symbols) ->
                        bind
                          (checkMatchPattern ~coverage globals symbols
                             (Some commonBindings) expected alternative)
                          (fun (alternative, otherBindings, symbols) ->
                            if
                              S.of_list
                                (List.map fst (M.bindings otherBindings))
                              <> S.of_list
                                   (List.map fst (M.bindings commonBindings))
                            then
                              Error
                                "Every branch of an or-pattern must bind the \
                                 same names"
                            else
                              map
                                (fun merged ->
                                  (alternative :: reversed, merged, symbols))
                                (M.fold
                                   (fun name (otherType, _) result ->
                                     bind result (fun merged ->
                                         match M.find_opt name merged with
                                         | Some (priorType, id) -> (
                                             match
                                               Unification.reconcileTypes None
                                                 priorType otherType
                                             with
                                             | Some commonType ->
                                                 Ok
                                                   (M.add name (commonType, id)
                                                      merged)
                                             | None ->
                                                 Error
                                                   ("Or-pattern binding '"
                                                  ^ name
                                                  ^ "' has inconsistent types"))
                                         | None ->
                                             Error
                                               ("Or-pattern binding '" ^ name
                                              ^ "' is missing in another branch"
                                               )))
                                   otherBindings (Ok commonBindings)))))
                  (Ok ([ firstPattern ], bindings, symbols))
                  rest
              in
              bind result (fun (reversed, commonBindings, symbols) ->
                  match NonEmptyList.tryFromList (List.rev reversed) with
                  | Some patterns -> Ok (C.POr patterns, commonBindings, symbols)
                  | None -> Error "Or-pattern requires an alternative")))
  (* `as`, record and Decimal patterns reach lowering as tests in the arm's
     guard (WrittenCollectionSupport.withoutStructuralTests); the coverage
     reading here only decides exhaustiveness. A record covers like the tuple
     of its fields in declaration order. *)
  | WT.MPAs (_, inner, (nameRange, name)) when coverage ->
      bind (checkMatchPattern ~coverage globals symbols prebound expected inner)
        (fun (inner, bindings, symbols) ->
          bind
            (checkMatchPattern ~coverage globals symbols prebound expected
               (WT.MPVariable (nameRange, name)))
            (fun (_, named, symbols) ->
              map
                (fun bindings -> (inner, bindings, symbols))
                (mergePatternBindings bindings named)))
  | WT.MPRecord (_, written) when coverage -> (
      match expected with
      | AST.TRecord (canonical, args) -> (
          match M.find_opt canonical globals.types with
          | None -> Error ("Unknown record type '" ^ canonical ^ "'")
          | Some entry ->
              bind
                (recordFields globals.internalAccess globals.types entry args)
                (fun declared ->
                  match
                    List.find_opt
                      (fun ((_, name), _) -> not (List.mem_assoc name declared))
                      written
                  with
                  | Some ((_, name), _) ->
                      Error ("Unknown field '" ^ name ^ "' on " ^ canonical)
                  | None ->
                      let fields =
                        List.map
                          (fun (name, typ) ->
                            ( Option.value
                                ~default:(WT.MPVariable (WT.mpRange pattern, "_"))
                                (List.find_map
                                   (fun ((_, field), pattern) ->
                                     if field = name then Some pattern else None)
                                   written),
                              typ ))
                          declared
                      in
                      map
                        (fun (patterns, bindings, symbols) ->
                          (C.PTuple patterns, bindings, symbols))
                        (children symbols M.empty [] fields)))
      | _ -> Error "Record pattern requires a record scrutinee")
  | WT.MPDecimal (range, unscaled, scale) when coverage ->
      checkMatchPattern ~coverage globals symbols prebound expected
        (WT.MPEnum
           ( range,
             (range, "DECIMAL"),
             [
               WT.MPInt (range, (range, unscaled));
               WT.MPInt64 (range, (range, Int64.of_int scale), range);
             ] ))
  | WT.MPAs _ | WT.MPRecord _ | WT.MPDecimal _ ->
      Crash.crash "a structural pattern reached checking without its guard"
  | WT.MPUnsupported (_, feature) ->
      Error
        ("can't compile: uses " ^ feature
       ^ ", which this compiler does not support")
  | WT.MPError _ -> Error "Invalid recovery pattern in validated source"

let[@warning "-4"] rec patternAlternatives = function
  | C.POr alternatives ->
      List.concat_map patternAlternatives (NonEmptyList.toList alternatives)
  | other -> [ other ]

let[@warning "-4"] patternCoversAny = function
  | C.PWildcard | C.PVariable _ -> true
  | _ -> false

let[@warning "-4"] rec patternCoversLiteral value pattern =
  if patternCoversAny pattern then true
  else
    match (value, pattern) with
    | C.UnitLiteral, C.PUnit -> true
    | C.BoolLiteral left, C.PBool right -> left = right
    | C.Int64Literal left, C.PInt64 right -> left = right
    | C.BigIntLiteral left, C.PBigInt right -> Z.equal left right
    | C.StringLiteral left, C.PString right -> left = right
    | C.CharLiteral left, C.PChar right -> left = right
    | C.FloatLiteral left, C.PFloat right -> left = right
    | C.TupleLiteral tuple, C.PTuple patterns ->
        let elements = C.tupleElementsToList tuple in
        List.length elements = List.length patterns
        && List.for_all2 patternCoversLiteral elements patterns
    | C.ListLiteral elements, C.PList patterns ->
        List.length elements = List.length patterns
        && List.for_all2 patternCoversLiteral elements patterns
    | _ -> false

let[@warning "-4"] matchIsExhaustive globals symbols scrutineeType scrutinee
    cases =
  let patterns =
    List.concat_map
      (fun (arm : C.matchCase) ->
        match arm.C.guard with
        | Some _ -> []
        | None ->
            List.concat_map patternAlternatives
              (NonEmptyList.toList arm.C.patterns))
      cases
  in
  let contains predicate = List.exists predicate patterns in
  let rec irrefutable = function
    | C.PWildcard | C.PVariable _ | C.PUnit -> true
    | C.PTuple patterns -> List.for_all irrefutable patterns
    | _ -> false
  in
  (* A record is covered like the tuple of its fields. Only fields some
     pattern tests need witnesses of their own; that keeps a wide record
     from multiplying out every field's cases. *)
  let rec tested arity index = function
    | C.PTuple fields ->
        (List.length fields = arity
        && not (irrefutable (List.nth fields index)))
        || List.exists (tested arity index) fields
    | C.PConstructor (_, fields) | C.PList fields ->
        List.exists (tested arity index) fields
    | C.PListCons (heads, tail) ->
        List.exists (tested arity index) (tail :: heads)
    | C.POr alternatives ->
        List.exists (tested arity index) (NonEmptyList.toList alternatives)
    | _ -> false
  in
  let rec witnesses typ =
    match typ with
    | AST.TBool -> [ C.PBool true; C.PBool false ]
    | AST.TUnit -> [ C.PUnit ]
    | AST.TList elementType ->
        C.PList []
        :: List.concat_map
             (fun head ->
               [
                 C.PList [ head ];
                 C.PListCons ([ head ], C.PListCons ([ head ], C.PWildcard));
               ])
             (witnesses elementType)
    | AST.TSum (canonical, _) -> (
        match M.find_opt canonical globals.types with
        | Some entry -> (
            match entry.definition with
            | WT.TDEnum variants ->
                List.mapi
                  (fun ordinal (_, (variant : WT.enumCaseSyntax)) ->
                    let name = snd variant.WT.name in
                    let tag =
                      caseTag globals.collidingCases globals.types canonical name ordinal
                    in
                    let id, _ =
                      WrittenCheckingState.internConstructor canonical name tag
                        symbols
                    in
                    C.PConstructor
                      ( id,
                        List.init (List.length variant.WT.fields) (fun _ ->
                            C.PWildcard) ))
                  variants
            | _ -> [ C.PWildcard ])
        | None -> [ C.PWildcard ])
    | AST.TRecord (canonical, args) -> (
        match
          Option.map
            (fun entry ->
              recordFields globals.internalAccess globals.types entry args)
            (M.find_opt canonical globals.types)
        with
        | Some (Ok fields) ->
            let arity = List.length fields in
            tupleWitnesses
              (List.mapi
                 (fun index (_, typ) ->
                   if List.exists (tested arity index) patterns then witnesses typ
                   else [ C.PWildcard ])
                 fields)
        | _ -> [ C.PWildcard ])
    | AST.TTuple types -> tupleWitnesses (List.map witnesses types)
    | _ -> [ C.PWildcard ]
  and tupleWitnesses fieldWitnesses =
    List.map
      (fun product -> C.PTuple product)
      (List.fold_left
         (fun products typeWitnesses ->
           List.concat_map
             (fun product ->
               List.map (fun witness -> product @ [ witness ]) typeWitnesses)
             products)
         [ [] ] fieldWitnesses)
  in
  let uncons = function
    | C.PList (head :: rest) -> Some (head, C.PList rest)
    | C.PListCons ([ head ], tail) -> Some (head, tail)
    | C.PListCons (head :: heads, tail) -> Some (head, C.PListCons (heads, tail))
    | _ -> None
  in
  let rec coversWitness pattern witness =
    if patternCoversAny pattern then true
    else
      match (pattern, witness) with
      (* A wildcard witness stands for a value of a type not known yet, such
         as the `'a` of an Option<'a> still being inferred: a tuple of
         variables covers it. *)
      | _, C.PWildcard -> irrefutable pattern
      | C.PBool left, C.PBool right -> left = right
      | C.PUnit, C.PUnit -> true
      | ( (C.PList _ | C.PListCons _), (C.PList _ | C.PListCons _) ) -> (
          (* One head at a time, so `x :: y :: rest` (one cons of two heads)
             is compared with the witness `x :: (y :: _)`. *)
          match (uncons pattern, uncons witness) with
          | None, None -> true
          | Some (left, leftRest), Some (right, rightRest) ->
              coversWitness left right && coversWitness leftRest rightRest
          | _ -> false)
      | ( C.PConstructor (leftId, leftFields),
          C.PConstructor (rightId, rightFields) )
        when leftId = rightId
             && List.length leftFields = List.length rightFields ->
          List.for_all2 coversWitness leftFields rightFields
      | C.PTuple left, C.PTuple right when List.length left = List.length right
        ->
          List.for_all2 coversWitness left right
      | C.POr alternatives, _ ->
          List.exists
            (fun alternative -> coversWitness alternative witness)
            (NonEmptyList.toList alternatives)
      | _ -> false
  in
  if contains patternCoversAny || contains (patternCoversLiteral scrutinee) then
    true
  else
    match scrutineeType with
    | AST.TUnit -> contains (function C.PUnit -> true | _ -> false)
    | AST.TBool ->
        contains (function C.PBool true -> true | _ -> false)
        && contains (function C.PBool false -> true | _ -> false)
    | AST.TTuple _ | AST.TList _ | AST.TRecord _ ->
        List.for_all
          (fun witness ->
            List.exists (fun pattern -> coversWitness pattern witness) patterns)
          (witnesses scrutineeType)
    | AST.TSum (canonical, args) -> (
        match M.find_opt canonical globals.types with
        | Some entry -> (
            match entry.definition with
            | WT.TDEnum variants ->
                List.for_all
                  (fun (_, (variant : WT.enumCaseSyntax)) ->
                    let name = snd variant.WT.name in
                    let substitution =
                      M.of_list (List.combine entry.params args)
                    in
                    match
                      ResultList.traverse
                        (fun (field : WT.enumFieldSyntax) ->
                          map
                            (Types.applySubst substitution)
                            (resolveWrittenType globals.internalAccess
                               globals.types entry.path (S.of_list entry.params)
                               field.WT.typ))
                        variant.WT.fields
                    with
                    | Error _ -> false
                    | Ok types ->
                        let isCase id patterns =
                          List.length patterns = List.length types
                          && WrittenCheckingState.constructorInfo id symbols
                             = Some (canonical, name)
                        in
                        (* a case whose fields are all wildcards covers every
                           witness, so the products aren't needed *)
                        contains (function
                          | C.PConstructor (id, patterns) ->
                              List.for_all patternCoversAny patterns
                              && isCase id patterns
                          | _ -> false)
                        ||
                        let products =
                          List.fold_left
                            (fun products typ ->
                              let typeWitnesses = witnesses typ in
                              List.concat_map
                                (fun product ->
                                  List.map
                                    (fun witness -> product @ [ witness ])
                                    typeWitnesses)
                                products)
                            [ [] ] types
                        in
                        List.for_all
                          (fun fields ->
                            contains (function
                              | C.PConstructor (id, patterns)
                                when isCase id patterns ->
                                  List.for_all2 coversWitness patterns fields
                              | _ -> false))
                          products)
                  variants
            | _ -> false)
        | None -> false)
    | _ -> false
