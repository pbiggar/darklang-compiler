(* Shared type inventories and structural-record checking from WrittenTypeSupport.ml. *)
module WT = WrittenTypes
module M = StringOrder.Map
module S = StringOrder.Set

let bind = Result.bind
let map = Result.map

type locals = (AST.semanticType * AST.bindingId) M.t

type checkedExpression =
  AST.semanticType * CheckedAST.expr * WrittenCheckingState.t

type functionSignature = {
  id : AST.functionId;
  traitMethod : (string * string) option;
  bounds : TraitCatalog.obligation list;
  typeParams : string list;
  parameters : AST.semanticType list;
  (* [] where the declaration names none, as for builtins *)
  parameterNames : string list;
  return : AST.semanticType;
}

type typeKind = RecordKind | SumKind | AliasKind

type typeEntry = {
  kind : typeKind;
  params : string list;
  path : string list;
  definition : WT.typeDefinition;
  bounds : WT.typeParamBound list;
  sameAs : string option;
}

type typeInventory = typeEntry M.t

(* Traits occupy their own identity catalog, never the nominal type inventory. *)
type traitSignature = {
  identity : string;
  methodOrder : string list;
  methodEffects : string list option M.t;
  traitParams : string list;
  requirements : TraitCatalog.obligation list;
  methods : functionSignature M.t;
}

type traitImplementation = {
  identity : string;
  traitName : string;
  selfType : AST.semanticType;
  typeParams : string list;
  bounds : TraitCatalog.obligation list;
  methodArguments : (AST.semanticType list * string list) M.t;
  traitArgs : AST.semanticType list;
  methodFunctions : functionSignature M.t;
}

(* Which `__` names a source may reference. darkc's own sources see every one;
   user and package code sees only those dark itself declares (imported
   interpreter sources, package-server units, its own declarations), so
   compiler helpers (raw memory, RawPtr, support modules) stay unreachable. *)
type internalAccess = { compilerSource : bool; darkDeclared : S.t }

let compilerAccess = { compilerSource = true; darkDeclared = S.empty }

type globals = {
  checked : bool;
  traits : traitSignature M.t;
  implementations : traitImplementation list;
  functions : functionSignature M.t;
  values : locals;
  types : typeInventory;
  collidingCases : S.t;
  internalAccess : internalAccess;
  typeParams : S.t;
  modulePath : string list;
  bounds : TraitCatalog.obligation list;
  returnBoundary : (AST.bindingId * AST.semanticType) option;
  (* the fn, parameter index and name a lambda being checked is passed as *)
  lambdaParameter : (string * int * string) option;
  (* the names the body being checked reads where nothing binds them; a
     speculative check of a part, missing the part's own bindings, can't tell *)
  freeNames : StringOrder.Set.t;
  (* the fns and values the source declares, by last name: one checked before
     its declaration is a forward reference, not an unbound name *)
  itemNames : StringOrder.Set.t;
}

let emptyGlobals =
  {
    checked = false;
    traits = M.empty;
    implementations = [];
    functions = M.empty;
    values = M.empty;
    types = M.empty;
    collidingCases = S.empty;
    internalAccess = { compilerSource = false; darkDeclared = S.empty };
    typeParams = S.empty;
    modulePath = [];
    bounds = [];
    returnBoundary = None;
    lambdaParameter = None;
    freeNames = StringOrder.Set.empty;
    itemNames = StringOrder.Set.empty;
  }

let[@warning "-4"] collidingCaseNames types =
  let byName =
    M.fold
      (fun owner entry grouped ->
        match entry.definition with
        | WT.TDEnum cases ->
            List.fold_left
              (fun grouped (_, (item : WT.enumCaseSyntax)) ->
                let name = snd item.WT.name in
                M.add name
                  (owner :: Option.value (M.find_opt name grouped) ~default:[])
                  grouped)
              grouped cases
        | _ -> grouped)
      types M.empty
  in
  M.fold
    (fun name owners result ->
      if S.cardinal (S.of_list owners) > 1 then S.add name result else result)
    byName S.empty

let caseTag colliding (types : typeInventory) owner caseName ordinal =
  if S.mem caseName colliding then
    let names =
      match M.find_opt owner types with
      | Some { definition = WT.TDEnum cases; _ } ->
          List.map (fun (_, (case : WT.enumCaseSyntax)) -> snd case.WT.name) cases
      | Some { definition = WT.TDAlias _ | WT.TDRecord _; _ } | None -> [ caseName ]
    in
    AST.constructorRuntimeIdentity owner caseName ordinal (List.length names)
      (List.filter (fun name -> S.mem name colliding) names)
  else ordinal

let qualifiedFnName (name : WT.qualifiedFnIdentifier) =
  List.map
    (fun ((identifier : WT.identifier), _) -> identifier.WT.name)
    name.WT.modules
  @ [ name.WT.fn.WT.name ]

(* [spelling] is the name as written; [resolved] the declaration it names, if
   any. An unresolved `__` spelling reports as internal, as before. *)
let hiddenInternal access spelling resolved =
  (not access.compilerSource)
  && List.exists (String.starts_with ~prefix:"__") spelling
  && not
       (Option.fold ~none:false
          ~some:(fun name -> S.mem name access.darkDeclared)
          resolved)

let internalNameError spelling =
  "Internal identifier not allowed in user code: " ^ String.concat "." spelling

let functionName globals segments =
  let spelling = String.concat "." segments in
  let candidates =
    NameResolution.candidateSpellings NameResolution.Callable globals.modulePath
      spelling
  in
  let fallback =
    match segments with
    | traitName :: _ when M.mem ("Darklang.Stdlib." ^ traitName) globals.traits
      ->
        [ "Darklang.Stdlib." ^ spelling ]
    | _ -> []
  in
  List.find_opt
    (fun candidate -> M.mem candidate globals.functions)
    (candidates @ fallback)

let resolveFunction globals segments =
  Option.bind (functionName globals segments) (fun name ->
      M.find_opt name globals.functions)

let valueName globals segments =
  List.find_opt
    (fun candidate -> M.mem candidate globals.values)
    (NameResolution.candidateSpellings NameResolution.Value globals.modulePath
       (String.concat "." segments))

let resolveValue globals segments =
  Option.bind (valueName globals segments) (fun name ->
      M.find_opt name globals.values)

let requireType expected actual =
  match expected with
  | Some typ when Option.is_none (Unification.reconcileTypes None typ actual) ->
      Error
        ("Expected "
        ^ StructuralFormat.semanticType typ
        ^ ", got "
        ^ StructuralFormat.semanticType actual)
  | _ -> Ok ()

(* A bare integer takes the integer type its place wants and must fit it; where nothing
   decides, it is an Int64. *)
let[@warning "-4"] bareIntegerType expected value =
  let z = Z.of_int64 value in
  let fits bits signed =
    let half = Z.shift_left Z.one (bits - 1) in
    if signed then Z.geq z (Z.neg half) && Z.lt z half
    else Z.geq z Z.zero && Z.lt z (Z.shift_left half 1)
  in
  let sized typ bits signed =
    if fits bits signed then Ok typ
    else
      Error
        (Int64.to_string value ^ " does not fit in "
        ^ StructuralFormat.semanticType typ)
  in
  match expected with
  | Some AST.TInt8 -> sized AST.TInt8 8 true
  | Some AST.TUInt8 -> sized AST.TUInt8 8 false
  | Some AST.TInt16 -> sized AST.TInt16 16 true
  | Some AST.TUInt16 -> sized AST.TUInt16 16 false
  | Some AST.TInt32 -> sized AST.TInt32 32 true
  | Some AST.TUInt32 -> sized AST.TUInt32 32 false
  | Some AST.TUInt64 -> sized AST.TUInt64 64 false
  | Some ((AST.TInt128 | AST.TUInt128 | AST.TInt) as typ) ->
      if typ = AST.TUInt128 && Int64.compare value 0L < 0 then sized typ 1 false
      else Ok typ
  | _ -> Ok AST.TInt64

let isBare (suffix : Tokenizer.tokenRange) = suffix.Tokenizer.start = suffix.Tokenizer.end_

let checkedLiteral expected symbols typ expression =
  let typ = WrittenCheckingState.resolve symbols typ in
  let expected = Option.map (WrittenCheckingState.resolve symbols) expected in
  Result.bind (requireType expected typ) (fun () ->
      let constrained =
        match expected with
        | None -> Ok symbols
        | Some wanted -> WrittenCheckingState.constrain wanted typ symbols
      in
      Result.map
        (fun symbols ->
          let typ = WrittenCheckingState.resolve symbols typ in
          let resolved =
            if typ = AST.TNever then AST.TNever
            else
              Option.value
                (Option.bind expected (fun wanted ->
                     Unification.reconcileTypes None
                       (WrittenCheckingState.resolve symbols wanted)
                       typ))
                ~default:typ
          in
          (resolved, expression, symbols))
        constrained)

(* Resolve the type syntax while retaining the compiler's nominal registry as
   the authority for custom names. No source AST type is constructed here. *)
let rec typeReference resolveCustom typeParams reference =
  let convert = typeReference resolveCustom typeParams in
  let convertMany references = ResultList.traverse convert references in
  match reference with
  | WT.TUnit _ -> Ok AST.TUnit
  | WT.TBool _ -> Ok AST.TBool
  | WT.TInt _ -> Ok AST.TInt
  | WT.TInt8 _ -> Ok AST.TInt8
  | WT.TUInt8 _ -> Ok AST.TUInt8
  | WT.TInt16 _ -> Ok AST.TInt16
  | WT.TUInt16 _ -> Ok AST.TUInt16
  | WT.TInt32 _ -> Ok AST.TInt32
  | WT.TUInt32 _ -> Ok AST.TUInt32
  | WT.TInt64 _ -> Ok AST.TInt64
  | WT.TUInt64 _ -> Ok AST.TUInt64
  | WT.TInt128 _ -> Ok AST.TInt128
  | WT.TUInt128 _ -> Ok AST.TUInt128
  | WT.TFloat _ -> Ok AST.TFloat64
  | WT.TChar _ -> Ok AST.TChar
  | WT.TString _ -> Ok AST.TString
  | WT.TDateTime _ -> Ok AST.TDateTime
  | WT.TUuid _ -> resolveCustom [] "Uuid" []
  | WT.TBlob _ -> Ok AST.TBlob
  | WT.TList (_, _, _, inner, _) ->
      map (fun typ -> AST.TList typ) (convert inner)
  | WT.TDict (_, _, _, key, _, value, _) ->
      bind (convert key) (fun key ->
          map (fun value -> AST.TDict (key, value)) (convert value))
  | WT.TTuple (_, first, _, second, rest, _, _) ->
      map
        (fun types -> AST.TTuple types)
        (convertMany (first :: second :: List.map snd rest))
  | WT.TFn (_, arguments, ret) ->
      bind
        (convertMany (List.map fst arguments))
        (fun arguments ->
          map (fun ret -> AST.TFunction (arguments, ret)) (convert ret))
  | WT.TVariable (_, _, (_, name)) ->
      if S.mem name typeParams then Ok (AST.TVar name)
      else Error ("Undeclared type parameter '" ^ name ^ "'")
  | WT.TCustom name ->
      bind (convertMany name.WT.typeArgs) (fun args ->
          resolveCustom
            (List.map
               (fun ((identifier : WT.identifier), _) -> identifier.WT.name)
               name.WT.modules)
            name.WT.typ.WT.name args)

(* Function annotations may introduce type parameters without listing them
   after the function name. Keep their first-seen order for positional calls. *)
let rec collectWrittenTypeParams found reference =
  let collect = collectWrittenTypeParams in
  let collectMany items = List.fold_left collect found items in
  match reference with
  | WT.TVariable (_, _, (_, name)) ->
      if List.mem name found then found else found @ [ name ]
  | WT.TList (_, _, _, inner, _) -> collect found inner
  | WT.TDict (_, _, _, key, _, value, _) -> collect (collect found key) value
  | WT.TTuple (_, first, _, second, rest, _, _) ->
      collectMany (first :: second :: List.map snd rest)
  | WT.TFn (_, arguments, ret) ->
      collect (collectMany (List.map fst arguments)) ret
  | WT.TCustom name -> collectMany name.WT.typeArgs
  | WT.TUnit _ | WT.TBool _ | WT.TInt _ | WT.TInt8 _ | WT.TUInt8 _ | WT.TInt16 _
  | WT.TUInt16 _ | WT.TInt32 _ | WT.TUInt32 _ | WT.TInt64 _ | WT.TUInt64 _
  | WT.TInt128 _ | WT.TUInt128 _ | WT.TFloat _ | WT.TChar _ | WT.TString _
  | WT.TDateTime _ | WT.TUuid _ | WT.TBlob _ ->
      found

let[@warning "-4"] resolveWrittenType internalAccess types modulePath typeParams
    reference =
  let rec convert seen path parameters syntax =
    typeReference (resolveCustom seen path) parameters syntax
  and resolveCustom seen path modules name args =
    match (internalAccess.compilerSource, modules, name, args) with
    | true, [], "RawPtr", [] -> Ok AST.TInternalRawPtr
    | false, [], "RawPtr", [] ->
        Error "RawPtr is reserved for compiler-internal source"
    | _, [], "Stream", [ element ] -> Ok (AST.TStream element)
    | _ -> (
        let segments = modules @ [ name ] in
        let spelling = String.concat "." segments in
        match
          List.find_map
            (fun candidate ->
              Option.map
                (fun metadata -> (candidate, metadata))
                (M.find_opt candidate types))
            (NameResolution.candidateSpellings NameResolution.Type path spelling)
        with
        | found
          when hiddenInternal internalAccess segments (Option.map fst found)
          ->
            Error (internalNameError segments)
        | None -> Error ("Unknown type '" ^ spelling ^ "'")
        | Some (canonical, entry)
          when List.length entry.params <> List.length args ->
            Error
              ("Type '" ^ canonical ^ "' expects "
              ^ string_of_int (List.length entry.params)
              ^ " arguments, got "
              ^ string_of_int (List.length args))
        | Some (canonical, entry) -> (
            match (entry.kind, entry.definition) with
            | RecordKind, _ -> Ok (AST.TRecord (canonical, args))
            | SumKind, _ -> Ok (AST.TSum (canonical, args))
            | AliasKind, WT.TDAlias target ->
                if S.mem canonical seen then
                  Error ("Cyclic type alias '" ^ canonical ^ "'")
                else
                  map
                    (Types.applyTypeArguments
                       (M.of_list (List.combine entry.params args)))
                    (convert (S.add canonical seen) entry.path
                       (S.of_list entry.params) target)
            | AliasKind, _ ->
                Crash.crash "Alias type entry has no alias definition"))
  in
  convert S.empty modulePath typeParams reference

let findNamedType globals (name : WT.qualifiedTypeIdentifier) =
  let segments =
    List.map
      (fun ((identifier : WT.identifier), _) -> identifier.WT.name)
      name.WT.modules
    @ [ name.WT.typ.WT.name ]
  in
  let spelling = String.concat "." segments in
  match
    List.find_map
      (fun canonical ->
        Option.map
          (fun entry -> (canonical, entry))
          (M.find_opt canonical globals.types))
      (NameResolution.candidateSpellings NameResolution.Type globals.modulePath
         spelling)
  with
  | found
    when hiddenInternal globals.internalAccess segments (Option.map fst found)
    ->
      Error (internalNameError segments)
  | Some found -> Ok found
  | None -> Error ("Unknown type '" ^ spelling ^ "'")

let[@warning "-4"] resolveNamedType globals expected
    (name : WT.qualifiedTypeIdentifier) inferredArgs =
  bind (findNamedType globals name) (fun (canonical, entry) ->
      bind
        (ResultList.traverse
           (resolveWrittenType globals.internalAccess globals.types
              globals.modulePath S.empty)
           name.WT.typeArgs)
        (fun givenArgs ->
          let args =
            match (givenArgs, expected, inferredArgs) with
            | [], Some wanted, Some inferred
              when Unification.containsTVar wanted ->
                inferred
            | [], Some (AST.TRecord (_, wantedArgs)), Some inferred
            | [], Some (AST.TSum (_, wantedArgs)), Some inferred
              when List.length wantedArgs <> List.length entry.params ->
                inferred
            | [], Some (AST.TRecord (wanted, inferred)), _
            | [], Some (AST.TSum (wanted, inferred)), _
              when wanted = canonical ->
                inferred
            | [], _, Some inferred -> inferred
            | _ -> givenArgs
          in
          if List.length args <> List.length entry.params then
            Error
              ("Type '" ^ canonical ^ "' expects "
              ^ string_of_int (List.length entry.params)
              ^ " arguments, got "
              ^ string_of_int (List.length args))
          else
            match entry.definition with
            | WT.TDAlias target ->
                bind
                  (map
                     (Types.applyTypeArguments
                        (M.of_list (List.combine entry.params args)))
                     (resolveWrittenType globals.internalAccess globals.types
                        entry.path (S.of_list entry.params) target))
                  (function
                    | AST.TRecord (targetName, targetArgs)
                    | AST.TSum (targetName, targetArgs) -> (
                        match M.find_opt targetName globals.types with
                        | Some targetEntry ->
                            Ok (targetName, targetEntry, targetArgs)
                        | None -> Error ("Unknown type '" ^ targetName ^ "'"))
                    | _ -> Ok (canonical, entry, args))
            | _ -> Ok (canonical, entry, args)))

let[@warning "-4"] recordFields internalAccess types entry args =
  match entry.definition with
  | WT.TDRecord fields ->
      let substitution = M.of_list (List.combine entry.params args) in
      ResultList.traverse
        (fun ((field : WT.recordFieldSyntax), _) ->
          map
            (fun typ ->
              (snd field.WT.name, Types.applyTypeArguments substitution typ))
            (resolveWrittenType internalAccess types entry.path
               (S.of_list entry.params) field.WT.typ))
        fields
  | _ -> Error "Expected a record type"

module KeyTypeSet = Set.Make (struct
  type t = AST.semanticType

  let compare = AST.compareSemanticType
end)

let[@warning "-4"] dictKeyAdmissibleType globals typ =
  let rec check seen typ =
    if KeyTypeSet.mem typ seen then true
    else
      let seen = KeyTypeSet.add typ seen in
      let all = List.for_all (check seen) in
      match typ with
      | AST.TFunction _ | AST.TStream _ | AST.TInternalRawPtr | AST.TNever ->
          false
      | AST.TList inner -> check seen inner
      | AST.TTuple args -> all args
      | AST.TDict (key, value) -> all [ key; value ]
      | AST.TRecord (name, args) | AST.TSum (name, args) -> (
          match M.find_opt name globals.types with
          | None -> false
          | Some entry -> (
              let fields =
                match entry.definition with
                | WT.TDRecord _ ->
                    Result.map (List.map snd)
                      (recordFields globals.internalAccess globals.types entry
                         args)
                | WT.TDEnum cases ->
                    let subst = M.of_list (List.combine entry.params args) in
                    ResultList.traverse
                      (fun (field : WT.enumFieldSyntax) ->
                        Result.map
                          (Types.applyTypeArguments subst)
                          (resolveWrittenType globals.internalAccess
                             globals.types entry.path (S.of_list entry.params)
                             field.WT.typ))
                      (List.concat_map
                         (fun (_, (case : WT.enumCaseSyntax)) -> case.WT.fields)
                         cases)
                | WT.TDAlias target ->
                    Result.map
                      (fun typ -> [ typ ])
                      (resolveWrittenType globals.internalAccess globals.types
                         entry.path (S.of_list entry.params) target)
              in
              match fields with Ok fields -> all fields | Error _ -> false))
      | _ -> true
  in
  check KeyTypeSet.empty typ

module TypePairSet = Set.Make (struct
  type t = AST.semanticType * AST.semanticType

  let compare (a, b) (c, d) =
    let order = AST.compareSemanticType a c in
    if order = 0 then AST.compareSemanticType b d else order
end)

(* Equality and dictionary keys use the field layout, even when source record
   declarations have different names. Keep ordinary assignments nominal. *)
let[@warning "-4"] structuralEqualityCompatible globals left right =
  let rec compatible seen left right =
    if Option.is_some (Unification.reconcileTypes None left right) then true
    else if TypePairSet.mem (left, right) seen then true
    else
      let seen = TypePairSet.add (left, right) seen in
      match (left, right) with
      | AST.TRecord (leftName, leftArgs), AST.TRecord (rightName, rightArgs)
        -> (
          let fields name args =
            Option.bind (M.find_opt name globals.types) (fun entry ->
                Result.to_option
                  (recordFields globals.internalAccess globals.types entry args))
          in
          match (fields leftName leftArgs, fields rightName rightArgs) with
          | Some leftFields, Some rightFields
            when List.length leftFields = List.length rightFields ->
              let rightByName = M.of_list rightFields in
              List.for_all
                (fun (name, typ) ->
                  Option.fold ~none:false ~some:(compatible seen typ)
                    (M.find_opt name rightByName))
                leftFields
          | _ -> false)
      | _ -> false
  in
  compatible TypePairSet.empty left right

let[@warning "-4"] convertStructuralRecord globals targetType actualType
    expression symbols =
  let rec convert target actual value symbols =
    if Option.is_some (Unification.reconcileTypes None target actual) then
      Ok (value, symbols)
    else
      match (target, actual) with
      | ( AST.TRecord (targetName, targetArgs),
          AST.TRecord (actualName, actualArgs) ) -> (
          match
            ( M.find_opt targetName globals.types,
              M.find_opt actualName globals.types )
          with
          | Some targetEntry, Some actualEntry ->
              bind
                (recordFields globals.internalAccess globals.types targetEntry
                   targetArgs) (fun targetFields ->
                  bind
                    (recordFields globals.internalAccess globals.types
                       actualEntry actualArgs) (fun actualFields ->
                      let actualByName =
                        M.of_list
                          (List.mapi
                             (fun index (name, typ) -> (name, (index, typ)))
                             actualFields)
                      in
                      let binding, afterBinding =
                        WrittenCheckingState.allocateBinding
                          "__structural_record" symbols
                      in
                      let typeId, afterType =
                        WrittenCheckingState.internType targetName afterBinding
                      in
                      let result =
                        List.fold_left
                          (fun state (targetIndex, (fieldName, fieldType)) ->
                            bind state (fun (reversed, currentSymbols) ->
                                match M.find_opt fieldName actualByName with
                                | None ->
                                    Error
                                      ("Record field '" ^ fieldName
                                     ^ "' is missing")
                                | Some (actualIndex, actualFieldType) ->
                                    let sourceField, afterSource =
                                      WrittenCheckingState.internField
                                        actualName fieldName actualIndex
                                        currentSymbols
                                    in
                                    bind
                                      (convert fieldType actualFieldType
                                         (CheckedAST.RecordAccess
                                            ( CheckedAST.Local binding,
                                              sourceField ))
                                         afterSource)
                                      (fun (converted, afterValue) ->
                                        let targetField, afterTarget =
                                          WrittenCheckingState.internField
                                            targetName fieldName targetIndex
                                            afterValue
                                        in
                                        Ok
                                          ( (targetField, converted) :: reversed,
                                            afterTarget ))))
                          (Ok ([], afterType))
                          (List.mapi
                             (fun index value -> (index, value))
                             targetFields)
                      in
                      bind result (fun (reversed, finalSymbols) ->
                          map
                            (fun fields ->
                              let reference : CheckedAST.recordReference =
                                {
                                  CheckedAST.typeId;
                                  typeArgs =
                                    List.map CheckedAST.checkedType targetArgs;
                                }
                              in
                              ( CheckedAST.Let
                                  ( CheckedAST.LPVariable binding,
                                    value,
                                    CheckedAST.RecordLiteral (reference, fields)
                                  ),
                                finalSymbols ))
                            (CheckedAST.completeRecordFields typeId
                               (List.length targetFields) (List.rev reversed)))))
          | _ -> Error "Unknown structural record type")
      | _ ->
          Error
            ("Cannot structurally convert "
            ^ StructuralFormat.semanticType actual
            ^ " to "
            ^ StructuralFormat.semanticType target)
  in
  convert targetType actualType expression symbols

let argumentCount count =
  string_of_int count ^ if count = 1 then " argument" else " arguments"

let tooFewArgumentsForFn name expected actual =
  name ^ " expects " ^ argumentCount expected ^ ", but got "
  ^ argumentCount actual ^ "; to supply the rest later, write a lambda"

let tooFewArgumentsForLambda expected actual =
  "Lambda expects " ^ argumentCount expected ^ ", but got "
  ^ argumentCount actual
  ^
  if actual = 1 then
    "; a tuple is one argument, taken apart with `fun((a, b)) -> ...`"
  else ""

(* The raise comes first; the lambda after it is never reached and only keeps
   the expression's lowered type a function, so a later call still lowers. *)
let[@warning "-4"] raiseAsFunction message typ =
  match typ with
  | AST.TFunction (parameter :: parameters, return) ->
      let wildcard typ =
        {
          CheckedAST.pattern = CheckedAST.LPWildcard;
          typ = CheckedAST.checkedType typ;
        }
      in
      CheckedAST.Sequence
        ( CheckedAST.RuntimeError message,
          CheckedAST.Lambda
            ( NonEmptyList.fromList (List.map wildcard (parameter :: parameters)),
              Some (CheckedAST.checkedType return),
              CheckedAST.RuntimeError message ) )
  | _ -> CheckedAST.RuntimeError message

(* English.articleFor, as the interpreter's errors pick "a" or "an". *)
let rec articleFor word =
  let length = String.length word in
  if length = 0 then ""
  else
    let first = word.[0] in
    let letter =
      (first >= 'a' && first <= 'z') || (first >= 'A' && first <= 'Z')
    in
    if length > 1 && not letter then articleFor (String.sub word 1 (length - 1))
    else if String.contains "AEIOUaeiou" first then
      let lower = String.lowercase_ascii word in
      if
        List.exists
          (fun prefix -> String.starts_with ~prefix lower)
          [ "uni"; "uint"; "uuid"; "url"; "use"; "usu"; "uti"; "eu" ]
      then "a"
      else "an"
    else "a"

let[@warning "-4"] typeText = function
  | AST.TFloat64 -> "Float64"
  | typ -> ValueRendering.evalTypeArgText typ

let withArticle typ =
  let text = typeText typ in
  articleFor text ^ " " ^ text

let ordinal n =
  let lastTwo = abs n mod 100 in
  string_of_int n
  ^
  if lastTwo >= 11 && lastTwo <= 13 then "th"
  else
    match lastTwo mod 10 with 1 -> "st" | 2 -> "nd" | 3 -> "rd" | _ -> "th"

let unboundVariable name =
  "There is no variable named `" ^ name ^ "`"
  ^
  if List.mem name [ "null"; "nil"; "undefined" ] then
    ". Dark has no null: a value that may be missing is an Option, `None` or \
     `Some(x)`"
  else ""

type failure =
  AST.semanticType ->
  CheckedAST.expr ->
  WrittenCheckingState.t ->
  CheckedAST.expr * WrittenCheckingState.t

let raising message : failure =
 fun _ _ symbols -> (CheckedAST.StringLiteral message, symbols)

let showing before typ value after symbols =
  let render, symbols =
    WrittenCheckingState.internFunction "Darklang.Stdlib.Test.__renderValue"
      symbols
  in
  let shown =
    CheckedAST.TypeApp
      (render, CheckedAST.checkedTypeArgs [ typ ], NonEmptyList.singleton value)
  in
  ( CheckedAST.InterpolatedString
      [
        CheckedAST.StringText before;
        CheckedAST.StringExpr shown;
        CheckedAST.StringText after;
      ],
    symbols )

(* a raise at [typ], so lowering sees the type the code around it expects *)
let raiseAt typ message symbols =
  let raise, symbols =
    WrittenCheckingState.internFunction "Darklang.Stdlib.__raise" symbols
  in
  ( CheckedAST.TypeApp
      ( raise,
        CheckedAST.checkedTypeArgs [ typ ],
        NonEmptyList.singleton message ),
    symbols )

let defer globals check symbols wanted expression first (failure : failure) =
  match first with
  | Error _ when globals.checked -> first
  | Ok _ -> first
  | Error _ -> (
      match check symbols None expression with
      | Error _ -> first
      | Ok (actual, value, symbols) ->
          let actual = WrittenCheckingState.resolve symbols actual in
          let wanted = WrittenCheckingState.resolve symbols wanted in
          if
            actual = AST.TNever
            || Option.is_some (Unification.reconcileTypes None wanted actual)
          then first
          else
            let binding, symbols =
              WrittenCheckingState.allocateBinding "deferred" symbols
            in
            let message, symbols =
              failure actual (CheckedAST.Local binding) symbols
            in
            let raise, symbols = raiseAt wanted message symbols in
            Ok
              ( wanted,
                CheckedAST.Let (CheckedAST.LPVariable binding, value, raise),
                symbols ))
