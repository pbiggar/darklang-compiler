(* Direct checking of tuples, lists, dictionaries, and match arms. *)
[@@@warning "-4"]

module WT = WrittenTypes
module C = CheckedAST
open! C
module M = StringOrder.Map

let bind = Result.bind
let map = Result.map

let orElse first fallback =
  match first with Some _ -> first | None -> fallback

(* in a collection, a lambda taking more arguments than the elements' type is
   another type, not one that raises when called short *)
let siblingExpected expected item =
  match (expected, item) with
  | Some (AST.TFunction (arguments, _)), WT.ELambda (_, patterns, _, _, _)
    when List.length arguments < List.length patterns ->
      None
  | _ -> expected

let tuple checkExpression literal globals locals symbols expected elements =
  let types =
    match expected with
    | Some (AST.TTuple types) when List.length types = List.length elements ->
        List.map Option.some types
    | _ -> []
  in
  let rec checkMany symbols reversed elements types =
    match elements with
    | [] -> Ok (List.rev reversed, symbols)
    | item :: tail ->
        let expected, rest =
          match types with head :: tail -> (head, tail) | [] -> (None, [])
        in
        bind (checkExpression globals locals symbols expected item)
          (fun (typ, expr, symbols) ->
            checkMany symbols ((typ, expr) :: reversed) tail rest)
  in
  bind (checkMany symbols [] elements types) (fun (elements, symbols) ->
      match elements with
      | (_, first) :: (_, second) :: rest ->
          literal expected symbols
            (AST.TTuple (List.map fst elements))
            (C.TupleLiteral { C.first; second; rest = List.map snd rest })
      | _ -> Error "Tuple syntax must contain at least two expressions")

let list checkExpression literal globals locals symbols expected
    (range : WrittenTypes.range) contents =
  let check = checkExpression globals locals in
  let elementExpected =
    match expected with Some (AST.TList typ) -> Some typ | _ -> None
  in
  let initial =
    match elementExpected with
    | Some typ when not (Unification.containsTVar typ) -> Some typ
    | _ ->
        List.find_map
          (fun (item, _) ->
            match check symbols None item with
            | Ok (typ, _, _)
              when typ <> AST.TNever && not (Unification.containsTVar typ) ->
                Some typ
            | _ -> None)
          contents
  in
  let rec elements symbols inferred reversed = function
    | [] -> Ok (List.rev reversed, inferred, symbols)
    | (item, _) :: tail ->
        bind (check symbols (siblingExpected inferred item) item)
          (fun (typ, expr, symbols) ->
            let next =
              match inferred with
              | Some current -> Unification.reconcileTypes None current typ
              | None -> Some typ
            in
            match next with
            | None -> Error "List elements must have the same type"
            | Some typ -> elements symbols (Some typ) (expr :: reversed) tail)
  in
  bind (elements symbols initial [] contents)
    (fun (elements, inferred, symbols) ->
      match orElse inferred elementExpected with
      | None ->
          (* Each `[]` has its own unknown element type, so `([], [])` or
             `f([], [])` does not make two lists one type. *)
          let element =
            Unification.emptyListElementVar ^ "_"
            ^ string_of_int range.Tokenizer.start.Tokenizer.row
            ^ "_"
            ^ string_of_int range.Tokenizer.start.Tokenizer.column
          in
          literal expected symbols (AST.TList (AST.TVar element))
            (C.ListLiteral [])
      | Some typ ->
          literal expected symbols (AST.TList typ) (C.ListLiteral elements))

let dict checkExpression literal globals locals symbols expected entries =
  let check = checkExpression globals locals in
  let types =
    match expected with
    | Some (AST.TDict (key, value)) -> Some (key, value)
    | _ -> None
  in
  let rec entriesLoop symbols types reversed = function
    | [] -> Ok (types, List.rev reversed, symbols)
    | (_, key, _, value) :: tail ->
        bind
          (check symbols (Option.map fst types) key)
          (fun (keyType, checkedKey, symbols) ->
            bind
              (check symbols
                 (siblingExpected (Option.map snd types) value)
                 value)
              (fun (valueType, checkedValue, symbols) ->
                match types with
                | None ->
                    entriesLoop symbols
                      (Some (keyType, valueType))
                      ((checkedKey, checkedValue) :: reversed)
                      tail
                | Some (wantedKey, wantedValue) -> (
                    match
                      ( Unification.reconcileTypes None wantedKey keyType,
                        Unification.reconcileTypes None wantedValue
                          valueType )
                    with
                    | Some key, Some value ->
                        entriesLoop symbols
                          (Some (key, value))
                          ((checkedKey, checkedValue) :: reversed)
                          tail
                    | _ ->
                        Error
                          "Dictionary entries must have the same key and \
                           value types")))
  in
  bind (entriesLoop symbols types [] entries) (fun (types, entries, symbols) ->
      let typ, symbols =
        match types with
        | Some (key, value) -> (AST.TDict (key, value), symbols)
        | None ->
            WrittenCheckingState.freshenType StringOrder.Set.empty
              (AST.TDict (AST.TVar "dictKey", AST.TVar "dictValue"))
              symbols
      in
      match typ with
      | AST.TDict (key, value) ->
          let checkKey, symbols =
            WrittenCheckingState.internFunction "__dict_check_key" symbols
          in
          let entries =
            List.map
              (fun (entryKey, entryValue) ->
                ( C.TypeApp
                    ( checkKey,
                      [ C.checkedType key ],
                      NonEmptyList.singleton entryKey ),
                  entryValue ))
              entries
          in
          literal expected symbols typ
            (C.DictLiteral (C.checkedType key, C.checkedType value, entries))
      | _ -> Crash.crash "Fresh dictionary type is not a dictionary")

(* An or-pattern below the top of an arm, `[x, 1 | 2]` or `x, (1 | 2)`, becomes one
   alternative per choice, `[x, 1] | [x, 2]`: they match the same values and bind the
   same names, and lowering only has to know top-level alternatives. *)
let rec nestedOr nested = function
  | C.POr alternatives ->
      nested || List.exists (nestedOr nested) (NonEmptyList.toList alternatives)
  | C.PConstructor (_, patterns) | C.PTuple patterns | C.PList patterns ->
      List.exists (nestedOr true) patterns
  | C.PListCons (heads, tail) ->
      List.exists (nestedOr true) heads || nestedOr true tail
  | _ -> false

let rec alternatives pattern =
  let product patterns =
    List.fold_right
      (fun pattern rests ->
        List.concat_map
          (fun choice -> List.map (fun rest -> choice :: rest) rests)
          (alternatives pattern))
      patterns [ [] ]
  in
  match pattern with
  | C.POr choices -> List.concat_map alternatives (NonEmptyList.toList choices)
  | C.PConstructor (id, patterns) ->
      List.map (fun patterns -> C.PConstructor (id, patterns)) (product patterns)
  | C.PTuple patterns -> List.map (fun patterns -> C.PTuple patterns) (product patterns)
  | C.PList patterns -> List.map (fun patterns -> C.PList patterns) (product patterns)
  | C.PListCons (heads, tail) ->
      List.concat_map
        (fun heads -> List.map (fun tail -> C.PListCons (heads, tail)) (alternatives tail))
        (product heads)
  | other -> [ other ]

(* `as`, record and Decimal patterns become tests in the arm's guard, and the
   arm's body matches them again to bind their names:

     | Some({ age = 30, name }) -> name
   is
     | Some(p) when (match p.age with | 30 -> true | _ -> false) ->
         let name = p.name in name

   An `as` at the top of an arm names the scrutinee. Exhaustiveness is decided
   on the patterns as written ([WrittenPatternSupport.checkMatchPattern
   ~coverage:true]), not on the guarded arms. *)
let scrutineeName = "match'scrutinee"

let rec structural = function
  | WT.MPAs _ | WT.MPRecord _ | WT.MPDecimal _ -> true
  | WT.MPEnum (_, _, patterns) | WT.MPOr (_, patterns) ->
      List.exists structural patterns
  | WT.MPTuple (_, first, _, second, rest, _, _) ->
      List.exists structural (first :: second :: List.map snd rest)
  | WT.MPList (_, items, _, _) ->
      List.exists (fun (pattern, _) -> structural pattern) items
  | WT.MPListCons (_, head, tail, _) -> structural head || structural tail
  | _ -> false

let rec containsOr = function
  | WT.MPOr _ -> true
  | WT.MPEnum (_, _, patterns) -> List.exists containsOr patterns
  | WT.MPTuple (_, first, _, second, rest, _, _) ->
      List.exists containsOr (first :: second :: List.map snd rest)
  | WT.MPList (_, items, _, _) ->
      List.exists (fun (pattern, _) -> containsOr pattern) items
  | WT.MPListCons (_, head, tail, _) -> containsOr head || containsOr tail
  | WT.MPAs (_, pattern, _) -> containsOr pattern
  | WT.MPRecord (_, fields) ->
      List.exists (fun (_, pattern) -> containsOr pattern) fields
  | _ -> false

(* One pattern per choice of every or-pattern in it. *)
let rec writtenAlternatives pattern =
  let product patterns =
    List.fold_right
      (fun pattern rests ->
        List.concat_map
          (fun choice -> List.map (fun rest -> choice :: rest) rests)
          (writtenAlternatives pattern))
      patterns [ [] ]
  in
  match pattern with
  | WT.MPOr (_, choices) -> List.concat_map writtenAlternatives choices
  | WT.MPEnum (range, name, fields) ->
      List.map (fun fields -> WT.MPEnum (range, name, fields)) (product fields)
  | WT.MPTuple (range, first, comma, second, rest, opening, closing) ->
      List.map
        (function
          | first :: second :: others ->
              WT.MPTuple
                ( range,
                  first,
                  comma,
                  second,
                  List.map2 (fun (comma, _) other -> (comma, other)) rest others,
                  opening,
                  closing )
          | _ -> Crash.crash "a tuple alternative lost its elements")
        (product (first :: second :: List.map snd rest))
  | WT.MPList (range, items, opening, closing) ->
      List.map
        (fun patterns ->
          WT.MPList
            ( range,
              List.map2 (fun (_, separator) pattern -> (pattern, separator)) items patterns,
              opening,
              closing ))
        (product (List.map fst items))
  | WT.MPListCons (range, head, tail, cons) ->
      List.concat_map
        (fun head ->
          List.map
            (fun tail -> WT.MPListCons (range, head, tail, cons))
            (writtenAlternatives tail))
        (writtenAlternatives head)
  | WT.MPAs (range, inner, name) ->
      List.map (fun inner -> WT.MPAs (range, inner, name)) (writtenAlternatives inner)
  | WT.MPRecord (range, fields) ->
      List.map
        (fun patterns ->
          WT.MPRecord (range, List.map2 (fun (name, _) pattern -> (name, pattern)) fields patterns))
        (product (List.map snd fields))
  | other -> [ other ]

type test =
  | Matches of WT.expr * WT.matchPattern
  | Equals of WT.expr * WT.expr

let rec irrefutable = function
  | WT.MPVariable _ | WT.MPUnit _ -> true
  | WT.MPTuple (_, first, _, second, rest, _, _) ->
      List.for_all irrefutable (first :: second :: List.map snd rest)
  | _ -> false

(* Replaces each `as`, record and Decimal pattern with a variable, and lists
   the tests on those variables in the order they are written. A replaced
   pattern is named by where it starts, which `'` keeps apart from any name
   in the source. *)
let rec stripStructural pattern =
  let named (range : WT.range) =
    Printf.sprintf "match'%d'%d" range.Tokenizer.start.Tokenizer.row
      range.Tokenizer.start.Tokenizer.column
  in
  let many patterns =
    let stripped = List.map stripStructural patterns in
    (List.map fst stripped, List.concat_map snd stripped)
  in
  match pattern with
  | WT.MPAs (_, inner, (range, name)) ->
      (WT.MPVariable (range, name), [ Matches (WT.EVariable (range, name), inner) ])
  | WT.MPRecord (range, fields) ->
      let record = named range in
      ( WT.MPVariable (range, record),
        List.map
          (fun (field, pattern) ->
            Matches
              ( WT.ERecordFieldAccess
                  (range, WT.EVariable (range, record), field, range),
                pattern ))
          fields )
  | WT.MPDecimal (range, unscaled, scale) ->
      let value = named range in
      let literal =
        ParserSupport.rootCase range "Decimal" "DECIMAL"
          [
            WT.EInt (range, (range, unscaled));
            WT.EInt64 (range, (range, Int64.of_int scale), range);
          ]
      in
      (WT.MPVariable (range, value), [ Equals (WT.EVariable (range, value), literal) ])
  | WT.MPEnum (range, name, fields) ->
      let fields, tests = many fields in
      (WT.MPEnum (range, name, fields), tests)
  | WT.MPTuple (range, first, comma, second, rest, opening, closing) -> (
      match many (first :: second :: List.map snd rest) with
      | first :: second :: others, tests ->
          ( WT.MPTuple
              ( range,
                first,
                comma,
                second,
                List.map2 (fun (comma, _) other -> (comma, other)) rest others,
                opening,
                closing ),
            tests )
      | _ -> Crash.crash "a tuple pattern lost its elements")
  | WT.MPList (range, items, opening, closing) ->
      let patterns, tests = many (List.map fst items) in
      ( WT.MPList
          ( range,
            List.map2 (fun (_, separator) pattern -> (pattern, separator)) items patterns,
            opening,
            closing ),
        tests )
  | WT.MPListCons (range, head, tail, cons) ->
      let head, headTests = stripStructural head in
      let tail, tailTests = stripStructural tail in
      (WT.MPListCons (range, head, tail, cons), headTests @ tailTests)
  | other -> (other, [])

let withoutStructuralTests (arms : WT.matchCase list) =
  let crash range =
    let name text = { WT.range; name = text } in
    WT.EApply
      ( range,
        WT.EFnName
          ( range,
            { WT.range; modules = [ (name "Builtin", range) ]; fn = name "crash" }
          ),
        [],
        [
          WT.EString
            ( range,
              None,
              [ WT.StringText (range, "a match arm was taken without its pattern") ],
              range,
              range );
        ] )
  in
  (* [final] under the tests. In a guard a failed test gives false; in the
     body, where the guard has passed, only the bindings matter. *)
  let rec within ~guard tests final =
    match tests with
    | [] -> final
    | Equals (value, literal) :: rest ->
        let inner = within ~guard rest final in
        if guard then
          let range = WT.exprRange value in
          WT.EIf
            ( range,
              WT.EInfix
                (range, (range, WT.InfixFnCall WT.ComparisonEquals), value, literal),
              inner,
              Some (WT.EBool (range, false)),
              range,
              range,
              None )
        else inner
    | Matches (value, pattern) :: rest -> (
        let range = WT.exprRange value in
        let pattern, nested = stripStructural pattern in
        let inner = within ~guard (nested @ rest) final in
        match pattern with
        | WT.MPVariable (_, "_") -> inner
        | WT.MPVariable (bindingRange, name) ->
            WT.ELet
              (range, WT.LPVariable (bindingRange, name), value, inner, range, range)
        | pattern ->
            let arm pat rhs =
              { WT.barRange = range; pat; arrowRange = range; whenCondition = None; rhs }
            in
            let fallback =
              if irrefutable pattern then []
              else
                [
                  arm (WT.MPVariable (range, "_"))
                    (if guard then WT.EBool (range, false) else crash range);
                ]
            in
            WT.EMatch (range, value, arm pattern inner :: fallback, range, range))
  in
  let rec refutable tests =
    List.exists
      (function
        | Equals _ -> true
        | Matches (_, pattern) ->
            let pattern, nested = stripStructural pattern in
            (not (irrefutable pattern)) || refutable nested)
      tests
  in
  let arm (original : WT.matchCase) pattern =
    let rec peel names = function
      | WT.MPAs (_, inner, (range, name)) ->
          let named =
            Matches (WT.EVariable (range, scrutineeName), WT.MPVariable (range, name))
          in
          peel (named :: names) inner
      | pattern -> (names, pattern)
    in
    let named, pattern = peel [] pattern in
    let pattern, tests = stripStructural pattern in
    let tests = named @ tests in
    let range = WT.mpRange pattern in
    let whenCondition =
      match original.WT.whenCondition with
      | Some (whenRange, guard) -> Some (whenRange, within ~guard:true tests guard)
      | None when refutable tests ->
          Some (range, within ~guard:true tests (WT.EBool (range, true)))
      | None -> None
    in
    { original with WT.pat = pattern; whenCondition; rhs = within ~guard:false tests original.WT.rhs }
  in
  List.concat_map
    (fun (original : WT.matchCase) ->
      let pattern = original.WT.pat in
      if not (structural pattern) then [ original ]
      else
        let rec peeled = function WT.MPAs (_, inner, _) -> peeled inner | other -> other in
        if structural (peeled pattern) && containsOr pattern then
          List.map (arm original) (writtenAlternatives pattern)
        else [ arm original pattern ])
    arms

(* An unannotated scrutinee, as a package fn's local fn parameter arrives,
   takes the one enum that has every case the arms name. *)
let enumOfCases (globals : WrittenTypeSupport.globals)
    (arms : WT.matchCase list) =
  let[@warning "-4"] rec names = function
    | WT.MPEnum (_, (_, name), _) -> [ name ]
    | WT.MPOr (_, alternatives) -> List.concat_map names alternatives
    | WT.MPAs (_, pattern, _) -> names pattern
    | _ -> []
  in
  match List.concat_map (fun (arm : WT.matchCase) -> names arm.WT.pat) arms with
  | [] -> None
  | wanted -> (
      let candidates =
        M.fold
          (fun canonical (entry : WrittenTypeSupport.typeEntry) found ->
            match entry.WrittenTypeSupport.definition with
            | WT.TDEnum cases
              when entry.WrittenTypeSupport.params = []
                   && List.for_all
                        (fun name ->
                          List.exists
                            (fun (_, (item : WT.enumCaseSyntax)) ->
                              snd item.WT.name = name)
                            cases)
                        wanted ->
                canonical :: found
            | _ -> found)
          globals.WrittenTypeSupport.types []
      in
      match candidates with [ canonical ] -> Some canonical | _ -> None)

let unmatchedRenderer = "Darklang.Stdlib.Test.__renderValue"

let unmatchedAccess (globals : WrittenTypeSupport.globals) =
  let access = globals.WrittenTypeSupport.internalAccess in
  let darkDeclared =
    StringOrder.Set.add unmatchedRenderer access.WrittenTypeSupport.darkDeclared
  in
  {
    globals with
    WrittenTypeSupport.internalAccess =
      { access with WrittenTypeSupport.darkDeclared };
  }

(* what the interpreter raises when no arm matches *)
let unmatchedArm range =
  let name text = { WT.range; name = text } in
  let value = "match'unmatched" in
  let text t = WT.StringText (range, t) in
  let rendered =
    WT.EApply
      ( range,
        WT.EFnName
          ( range,
            {
              WT.range;
              modules =
                List.map
                  (fun m -> (name m, range))
                  [ "Darklang"; "Stdlib"; "Test" ];
              fn = name "__renderValue";
            } ),
        [],
        [ WT.EVariable (range, value) ] )
  in
  let message =
    WT.EString
      ( range,
        Some range,
        [
          text "No matching case found for ";
          WT.StringInterpolation (range, rendered, range, range);
          text ". Add a case for it, or `| _ -> ...` to catch every other value";
        ],
        range,
        range )
  in
  {
    WT.barRange = range;
    pat = WT.MPVariable (range, value);
    arrowRange = range;
    whenCondition = None;
    rhs =
      WT.EApply
        ( range,
          WT.EFnName
            ( range,
              {
                WT.range;
                modules = [ (name "Builtin", range) ];
                fn = name "crash";
              } ),
          [],
          [ message ] );
  }

let matchExpression checkExpression literal globals locals symbols expected
    scrutinee written =
  let restructured =
    List.exists (fun (arm : WT.matchCase) -> structural arm.WT.pat) written
  in
  let cases = withoutStructuralTests written in
  bind
    (bind (checkExpression globals locals symbols None scrutinee)
       (fun (scrutineeType, checkedScrutinee, symbols) ->
         match WrittenCheckingState.resolve symbols scrutineeType with
         | AST.TInferenceVar _ as unknown -> (
             match enumOfCases globals written with
             | Some canonical ->
                 let known = AST.TSum (canonical, []) in
                 Result.map
                   (fun symbols -> (known, checkedScrutinee, symbols))
                   (WrittenCheckingState.constrain unknown known symbols)
             | None -> Ok (scrutineeType, checkedScrutinee, symbols))
         | _ -> Ok (scrutineeType, checkedScrutinee, symbols)))
    (fun (scrutineeType, checkedScrutinee, symbols) ->
      let scrutineeBinding, locals, symbols =
        if restructured then
          let id, symbols =
            WrittenCheckingState.allocateBinding scrutineeName symbols
          in
          (Some id, M.add scrutineeName (scrutineeType, id) locals, symbols)
        else (None, locals, symbols)
      in
      (* Exhaustiveness reads the arms as written. *)
      let coverage symbols =
        List.fold_left
          (fun result (arm : WT.matchCase) ->
            bind result (fun (reversed, symbols) ->
                map
                  (fun (pattern, _, symbols) ->
                    let patterns =
                      if nestedOr false pattern then
                        NonEmptyList.fromList (alternatives pattern)
                      else
                        match pattern with
                        | C.POr alternatives -> alternatives
                        | other -> NonEmptyList.singleton other
                    in
                    let guard =
                      Option.map (fun _ -> C.UnitLiteral) arm.WT.whenCondition
                    in
                    ( ({ patterns; guard; body = C.UnitLiteral } : C.matchCase)
                      :: reversed,
                      symbols ))
                  (WrittenPatternSupport.checkMatchPattern ~coverage:true globals
                     symbols None scrutineeType arm.WT.pat)))
          (Ok ([], symbols)) written
        |> Result.map (fun (reversed, symbols) -> (List.rev reversed, symbols))
      in
      let armLocals bindings =
        M.union (fun _ _ newer -> Some newer) locals bindings
      in
      let resultHint =
        match expected with
        | Some _ -> expected
        | None ->
            List.find_map
              (fun (arm : WT.matchCase) ->
                match
                  WrittenPatternSupport.checkMatchPattern globals symbols None
                    scrutineeType arm.WT.pat
                with
                | Error _ -> None
                | Ok (_, bindings, afterPattern) -> (
                    match
                      checkExpression globals (armLocals bindings) afterPattern
                        None arm.WT.rhs
                    with
                    | Ok (typ, _, _) -> Some typ
                    | Error _ -> None))
              cases
      in
      let rec checkCasesIn globals symbols resultType reversed = function
        | [] -> (
            match resultType with
            | None -> Error "Match expression must have at least one case"
            | Some typ -> Ok (typ, List.rev reversed, symbols))
        | (arm : WT.matchCase) :: tail ->
            bind
              (WrittenPatternSupport.checkMatchPattern globals symbols None
                 scrutineeType arm.WT.pat) (fun (pattern, bindings, symbols) ->
                let locals = armLocals bindings in
                let guardResult =
                  match arm.WT.whenCondition with
                  | None -> Ok (None, symbols)
                  | Some (_, guard) ->
                      map
                        (fun (_, expr, symbols) -> (Some expr, symbols))
                        (checkExpression globals locals symbols (Some AST.TBool)
                           guard)
                in
                bind guardResult (fun (guard, symbols) ->
                    let bodyExpected =
                      orElse
                        (Option.bind resultType (fun typ ->
                             if typ = AST.TNever then None else Some typ))
                        resultHint
                    in
                    bind
                      (checkExpression globals locals symbols bodyExpected
                         arm.WT.rhs) (fun (bodyType, body, symbols) ->
                        let joined =
                          match (resultType, bodyType) with
                          | Some AST.TNever, typ -> Ok typ
                          | Some typ, AST.TNever -> Ok typ
                          | None, typ -> Ok typ
                          | Some typ, other -> (
                              match
                                Unification.reconcileTypes None typ other
                              with
                              | Some typ -> Ok typ
                              | None ->
                                  Error "Match arm result types do not agree")
                        in
                        bind joined (fun typ ->
                            let patterns =
                              if nestedOr false pattern then
                                NonEmptyList.fromList (alternatives pattern)
                              else
                                match pattern with
                                | C.POr alternatives -> alternatives
                                | other -> NonEmptyList.singleton other
                            in
                            let arm : C.matchCase = { patterns; guard; body } in
                            checkCasesIn globals symbols (Some typ)
                              (arm :: reversed) tail))))
      in
      let checkCases = checkCasesIn globals in
      bind (checkCases symbols None [] cases) (fun (typ, cases, symbols) ->
          bind
            (if restructured then coverage symbols else Ok (cases, symbols))
            (fun (covering, symbols) ->
              bind
                (if
                   WrittenPatternSupport.matchIsExhaustive globals symbols
                     (WrittenCheckingState.resolve symbols scrutineeType)
                     checkedScrutinee covering
                 then Ok (cases, symbols)
                 else if globals.WrittenTypeSupport.checked then
                   Error "Non-exhaustive match expression"
                 else
                   map
                     (fun (_, cases, symbols) -> (cases, symbols))
                     (checkCasesIn (unmatchedAccess globals) symbols (Some typ)
                        (List.rev cases)
                        [ unmatchedArm (WT.exprRange scrutinee) ]))
              @@ fun (cases, symbols) ->
                match NonEmptyList.tryFromList cases with
                | None -> Error "Match expression must have at least one case"
                | Some arms ->
                    literal expected symbols typ
                      (match scrutineeBinding with
                      | None -> C.Match (checkedScrutinee, arms)
                      | Some id ->
                          C.Let
                            ( C.LPVariable id,
                              checkedScrutinee,
                              C.Match (C.Local id, arms) )))))
