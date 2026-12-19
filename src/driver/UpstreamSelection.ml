(* UpstreamSelection.ml - Which imported declarations darkc compiles, worked out by darkc itself. *)
[@@@warning "-4"]

module W = WrittenTypes
module A = CompilerAnnotations
module I = SourceInventory
module S = SourceSelection
module M = StringOrder.Map

type decisions = { roots : unit M.t; chosen : A.disposition M.t }

let key file name = file ^ "\t" ^ name

let isDeclaration (node : S.node) =
  match node.S.declaration with
  | W.DFunction _ | W.DValue _ | W.DType _ | W.DTrait _ | W.DImpl _ -> true
  | W.DModule _ | W.DTest _ | W.DAssertion _ | W.DExpr _ -> false

(* Set the decided dispositions on a source's declarations; tests keep theirs. *)
let annotateWith roots decisions (file, (source : I.source)) =
  if not (M.mem file roots) then (file, source)
  else
    let entry (entry : I.entry) =
      if I.isTest entry.I.kind then entry
      else
        match M.find_opt (key file entry.I.name) decisions with
        | Some disposition -> { entry with I.disposition }
        | None -> { entry with I.disposition = A.Run }
    in
    (file, { source with I.entries = List.map entry source.I.entries })

(* A built-in type is spelled the same in every module (upstream's `BigInt` is darkc's
   `Int`), so an impl for one is the same implementation whichever module declares it. *)
let builtinTarget (typ : W.typeReference) =
  match typ with
  | W.TList _ | W.TDict _ | W.TCustom _ | W.TVariable _ | W.TTuple _ | W.TFn _ -> false
  | _ -> true

(* Two imported impls of one trait for one type, from different files, are one
   implementation: the trait is resolved, the members and docs left out. *)
let selectionKey traits (node : S.node) =
  match node.S.declaration with
  | W.DImpl impl -> (
      let spelling =
        List.map
          (fun ((part : W.identifier), _) -> part.W.name)
          impl.W.trait_.W.modules
        @ [ impl.W.trait_.W.typ.W.name ]
        |> String.concat "."
      in
      let candidates =
        NameResolution.candidateSpellings NameResolution.Type node.S.path
          spelling
        @
        if String.contains spelling '.' then []
        else [ "Darklang.Stdlib." ^ spelling ]
      in
      match List.find_opt (fun name -> M.mem name traits) candidates with
      | None -> "impl:" ^ node.S.name
      | Some identity ->
          let trait_ =
            {
              impl.W.trait_ with
              W.modules = [];
              typ = { impl.W.trait_.W.typ with W.name = identity };
            }
          in
          "impl:"
          ^ (if builtinTarget impl.W.forType then ""
             else String.concat "." node.S.path)
          ^ ":"
          ^ WrittenFormatter.syntaxKey
              {
                W.range = W.synthRange;
                declarations =
                  [
                    W.DImpl
                      { impl with W.trait_; members = []; description = "" };
                  ];
                exprsToEval = [];
              })
  | W.DFunction _ | W.DValue _ | W.DType _ | W.DTrait _ | W.DModule _
  | W.DTest _ | W.DAssertion _ | W.DExpr _ ->
      S.kind node.S.declaration ^ ":" ^ node.S.name

let rec indexOf text pattern from =
  if from + String.length pattern > String.length text then None
  else if String.sub text from (String.length pattern) = pattern then Some from
  else indexOf text pattern (from + 1)

(* "A: B: message" reports B's failure while checking A: the names, innermost first. *)
let names message =
  let rec loop found text =
    match indexOf text ": " 0 with
    | Some index when not (String.contains (String.sub text 0 index) ' ') ->
        loop
          (String.sub text 0 index :: found)
          (String.sub text (index + 2) (String.length text - index - 2))
    | Some _ | None -> found
  in
  let after prefix =
    Option.map
      (fun index ->
        let rest =
          String.sub message
            (index + String.length prefix)
            (String.length message - index - String.length prefix)
        in
        match String.index_opt rest ' ' with
        | Some space -> String.sub rest 0 space
        | None -> rest)
      (indexOf message prefix 0)
  in
  let implementations =
    String.split_on_char ' ' message
    |> List.map (fun word ->
        String.trim (String.map (fun c -> if c = ',' || c = ':' then ' ' else c) word))
    |> List.filter (fun word -> Option.is_some (indexOf word "__trait_impl_" 0))
  in
  let prefixes = loop [] message in
  List.filter (fun word -> not (List.mem word prefixes)) implementations
  @ List.filter_map Fun.id
      [
        after "Replacement contract mismatch for ";
        after "Duplicate selected declaration: ";
      ]
  @ prefixes
  |> List.map (fun name ->
      if String.ends_with ~suffix:":" name then
        String.sub name 0 (String.length name - 1)
      else name)

(* Checker messages, one per failure, with continuation lines folded in. *)
let messages error =
  List.fold_left
    (fun found line ->
      match found with
      | previous :: rest when line <> "" && (line.[0] = ' ' || line.[0] = '\t')
        ->
          (previous ^ " " ^ String.trim line) :: rest
      | _ -> if String.trim line = "" then found else line :: found)
    []
    (String.split_on_char '\n' error)
  |> List.rev

let reason message =
  if
    List.exists
      (fun pattern -> Option.is_some (indexOf message pattern 0))
      [
        "Unknown function";
        "Unknown type";
        "Unknown constructor";
        "Unknown trait";
      ]
  then "upstream-dependency"
  else "compiler-gap"

let clip text =
  if String.length text <= 400 then text else String.sub text 0 400

(* The impl a generated `Type.__trait_impl_N[.member]` name belongs to. *)
let implementationName name =
  match indexOf name "__trait_impl_" 0 with
  | None -> None
  | Some index ->
      let rec digits at =
        if at < String.length name && name.[at] >= '0' && name.[at] <= '9' then
          digits (at + 1)
        else at
      in
      Some (String.sub name 0 (digits (index + 13)))

(* Every selected impl by the name its methods are checked under. *)
let implementations roots (chosen : S.node list) =
  List.fold_left
    (fun (ordinal, found) (node : S.node) ->
      match node.S.declaration with
      | W.DImpl impl ->
          ( ordinal + 1,
            if not (M.mem node.S.file roots) then found
            else
              M.add
                (String.concat "."
                   (WrittenTraitSupport.implementationPath node.S.path impl
                      ordinal))
                node found )
      | _ -> (ordinal, found))
    (0, M.empty) chosen
  |> snd

let lastSegment name =
  match List.rev (String.split_on_char '.' name) with
  | segment :: _ -> segment
  | [] -> name

let bodies (node : S.node) =
  match node.S.declaration with
  | W.DFunction fn -> [ fn.W.body ]
  | W.DValue value -> [ value.W.body ]
  | W.DImpl impl ->
      List.map
        (function W.IMethod fn -> fn.W.body | W.IAlias value -> value.W.body)
        impl.W.members
  | W.DModule _ | W.DType _ | W.DTrait _ | W.DExpr _ | W.DAssertion _ | W.DTest _ -> []

(* Whether a written name may name the declaration [name]: resolution only
   ever adds module prefixes. *)
let mayName written name =
  name = written || String.ends_with ~suffix:("." ^ written) name

let compute ~check ~roots ~supplements sources =
  let nodes files =
    List.concat_map
      (fun file ->
        match List.assoc_opt file sources with
        | Some source -> List.filter isDeclaration (S.nodes file source)
        | None -> [])
      files
  in
  let upstream = nodes roots and own = nodes supplements in
  let rootSet = M.of_list (List.map (fun root -> (root, ())) roots) in
  let traits =
    List.fold_left
      (fun traits (node : S.node) ->
        match node.S.declaration with
        | W.DTrait _ -> M.add node.S.name () traits
        | _ -> traits)
      M.empty (upstream @ own)
  in
  let ownNames =
    List.fold_left
      (fun found (node : S.node) ->
        M.add (S.kind node.S.declaration ^ ":" ^ node.S.name) node.S.file found)
      M.empty own
  in
  let replacements =
    List.fold_left
      (fun found (node : S.node) ->
        let replaceable =
          match node.S.declaration with
          | W.DFunction _ | W.DType _ | W.DValue _ -> true
          | _ -> false
        in
        match
          M.find_opt (S.kind node.S.declaration ^ ":" ^ node.S.name) ownNames
        with
        | Some file when replaceable ->
            M.add
              (key node.S.file node.S.name)
              (A.Replace
                 {
                   target = file ^ "#" ^ node.S.name;
                   reason = "compiler-implementation";
                 })
              found
        | Some _ | None -> found)
      M.empty upstream
  in
  (* Copies of one declaration in several files: the first that compiles is kept. *)
  let groups =
    List.fold_left
      (fun groups (node : S.node) ->
        let group = selectionKey traits node in
        M.add group
          (Option.value (M.find_opt group groups) ~default:[] @ [ node ])
          groups)
      M.empty
      (List.filter
         (fun (n : S.node) ->
           match n.S.declaration with W.DImpl _ -> true | _ -> false)
         own
      @ upstream)
    |> M.filter (fun _ (copies : S.node list) ->
        List.length
          (List.sort_uniq compare
             (List.map (fun (n : S.node) -> n.S.file) copies))
        > 1)
  in
  let byName =
    List.fold_left
      (fun found (node : S.node) ->
        M.add node.S.name
          (key node.S.file node.S.name
          :: Option.value (M.find_opt node.S.name found) ~default:[])
          found)
      M.empty upstream
  in
  let decide blocked =
    let duplicates =
      M.fold
        (fun _ copies found ->
          match
            List.filter
              (fun (n : S.node) -> not (M.mem (key n.S.file n.S.name) blocked))
              copies
          with
          | [] -> found
          | kept :: others ->
              List.fold_left
                (fun found (n : S.node) ->
                  M.add (key n.S.file n.S.name)
                    (A.Blocked
                       {
                         reason = "duplicate";
                         diagnostic =
                           Some ("Already selected from " ^ kept.S.file);
                       })
                    found)
                found others)
        groups M.empty
    in
    M.union
      (fun _ blocked _ -> Some blocked)
      blocked
      (M.union (fun _ d _ -> Some d) duplicates replacements)
  in
  let live decisions name =
    List.filter
      (fun k ->
        match M.find_opt k decisions with
        | Some (A.Blocked _) -> false
        | _ -> true)
      (Option.value (M.find_opt name byName) ~default:[])
  in
  let blame decisions impls message =
    let resolve name =
      match
        Option.bind (implementationName name) (fun n -> M.find_opt n impls)
      with
      | Some (node : S.node) -> [ key node.S.file node.S.name ]
      | None -> (
          match live decisions name with
          | [] -> (
              match List.rev (String.split_on_char '.' name) with
              | _ :: (_ :: _ as parent) ->
                  let parent = String.concat "." (List.rev parent) in
                  if M.mem parent traits then live decisions parent else []
              | _ -> [])
          | found -> found)
    in
    List.find_map
      (fun name ->
        match resolve name with [ found ] -> Some found | _ -> None)
      (names message)
  in
  let contract message =
    let prefix = "Replacement contract mismatch for " in
    match indexOf message prefix 0 with
    | None -> None
    | Some index ->
        let rest =
          String.sub message
            (index + String.length prefix)
            (String.length message - index - String.length prefix)
        in
        let name = List.hd (String.split_on_char ' ' rest) in
        let name =
          if String.ends_with ~suffix:":" name then
            String.sub name 0 (String.length name - 1)
          else name
        in
        Some
          (List.filter
             (fun k -> M.mem k replacements)
             (Option.value (M.find_opt name byName) ~default:[]))
  in
  (* After the first full check, a round re-checks only the fn bodies that may
     name what the round before left out; a full check confirms the end. *)
  let written =
    List.map
      (fun (node : S.node) ->
        (node.S.name, List.concat_map WrittenSource.expressionNames (bodies node)))
      (upstream @ own)
  in
  let affected names =
    let byLast =
      List.fold_left
        (fun found name -> M.add (lastSegment name) name found)
        M.empty names
    in
    let hit =
      List.fold_left
        (fun hit (name, uses) ->
          if
            List.exists
              (fun used ->
                match M.find_opt (lastSegment used) byLast with
                | Some _ -> List.exists (fun n -> mayName used n) names
                | None -> false)
              uses
          then M.add name () hit
          else hit)
        M.empty written
    in
    fun name ->
      M.mem name hit || Option.is_some (indexOf name "__trait_impl_" 0)
  in
  let callables =
    List.fold_left
      (fun found (node : S.node) ->
        match node.S.declaration with
        | W.DFunction _ | W.DValue _ -> M.add node.S.name () found
        | _ -> found)
      M.empty upstream
  in
  let rec loop ?only settled blocked =
    let decisions = decide blocked in
    let annotated = List.map (annotateWith rootSet decisions) sources in
    let select contracts =
      S.choose ~checkContracts:contracts ~context:SourceContracts.emptyContext
        ~roots ~supplements ~sources:annotated
    in
    (* Contracts are settled first, before any import is blamed for a
       replacement it was checked against; they are checked again at the end. *)
    let contracts =
      if settled then []
      else
        match select true with
        | Ok _ -> []
        | Error error ->
            List.filter (fun m -> Option.is_some (contract m)) (messages error)
    in
    let failure, impls =
      if contracts <> [] then (Some (String.concat "\n" contracts), M.empty)
      else
        match select false with
        | Error error -> (Some error, M.empty)
        | Ok selected -> (
            let impls = implementations rootSet selected.S.chosen in
            match check ?only (List.map snd selected.S.units) with
            | Error error -> (Some error, impls)
            | Ok () when Option.is_some only -> (Some "", impls)
            | Ok () -> (
                match select true with
                | Ok _ -> (None, impls)
                | Error error -> (Some error, impls)))
    in
    match failure with
    | None -> Ok { roots = rootSet; chosen = decisions }
    | Some "" -> loop settled blocked
    | Some error ->
        let before = blocked in
        (* a replacement whose contract differs leaves the import out, so
           darkc's own code keeps the shape it was written for *)
        let blocked, stuck =
          List.fold_left
            (fun (blocked, stuck) message ->
              match blame decisions impls message with
              | Some found when not (M.mem found blocked) ->
                  ( M.add found
                      (A.Blocked
                         { reason = reason message; diagnostic = Some (clip message) })
                      blocked,
                    stuck )
              | Some _ | None -> (blocked, message :: stuck))
            (blocked, []) (messages error)
        in
        let fresh =
          M.fold
            (fun k _ found ->
              if M.mem k before then found
              else
                match String.index_opt k '\t' with
                | Some tab -> String.sub k (tab + 1) (String.length k - tab - 1) :: found
                | None -> found)
            blocked []
        in
        if List.length stuck = List.length (messages error) then
          Error
            ("No imported declaration to leave out for these failures:\n"
            ^ String.concat "\n" (List.rev stuck))
        else if fresh = [] then loop (contracts = []) blocked
        else if List.for_all (fun name -> M.mem name callables) fresh then
          loop ~only:(affected fresh) (contracts = []) blocked
        else
          (* a type, trait or impl left out can break any body: settle the
             declarations first, then check every body *)
          loop ~only:(fun _ -> false) (contracts = []) blocked
  in
  loop ~only:(fun _ -> false) false M.empty

let annotate decisions = annotateWith decisions.roots decisions.chosen

let blocked decisions =
  M.fold
    (fun k disposition found ->
      match (disposition, String.index_opt k '\t') with
      | A.Blocked { reason; diagnostic }, Some tab ->
          ( String.sub k 0 tab,
            String.sub k (tab + 1) (String.length k - tab - 1),
            reason,
            Option.value diagnostic ~default:"" )
          :: found
      | _ -> found)
    decisions.chosen []
  |> List.rev

(* One line per decision: file, item, then "blocked" with reason and
   diagnostic, or "replace" with target and reason. *)
let toText decisions =
  M.fold
    (fun k disposition lines ->
      match disposition with
      | A.Blocked { reason; diagnostic } ->
          String.concat "\t"
            [ k; "blocked"; reason; Option.value diagnostic ~default:"" ]
          :: lines
      | A.Replace { target; reason } ->
          String.concat "\t" [ k; "replace"; target; reason ] :: lines
      | A.Run | A.ErrorMessage _ | A.Excluded _ | A.Xfail _ -> lines)
    decisions.chosen []
  |> List.rev
  |> fun lines ->
  String.concat "\t" (List.map fst (M.bindings decisions.roots))
  ^ "\n"
  ^ String.concat "" (List.map (fun line -> line ^ "\n") lines)

let ofText text =
  match String.split_on_char '\n' text with
  | [] -> None
  | roots :: lines ->
      let roots =
        M.of_list
          (List.map (fun root -> (root, ())) (String.split_on_char '\t' roots))
      in
      List.fold_left
        (fun found line ->
          Option.bind found (fun chosen ->
              match String.split_on_char '\t' line with
              | [ "" ] -> Some chosen
              | [ file; item; "blocked"; reason; diagnostic ] ->
                  Some
                    (M.add (key file item)
                       (A.Blocked
                          {
                            reason;
                            diagnostic =
                              (if diagnostic = "" then None else Some diagnostic);
                          })
                       chosen)
              | [ file; item; "replace"; target; reason ] ->
                  Some
                    (M.add (key file item)
                       (A.Replace { target; reason })
                       chosen)
              | _ -> None))
        (Some M.empty) lines
      |> Option.map (fun chosen -> { roots; chosen })
