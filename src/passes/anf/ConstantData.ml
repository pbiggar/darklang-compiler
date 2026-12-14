(*
   ConstantData.ml - Build large constant values from data instead of code.

   A constant literal (a list of records of strings, say) lowers to one
   allocation and a few stores per node, which is hundreds of bytes of machine
   code per node. When a straight-line run of such constructions builds at
   least [minObjects] blocks from literals alone, the run is replaced by one
   call to Stdlib.__Literal.__build with a string literal that describes the
   blocks; the call allocates and fills them the same way, so ownership and
   layout are unchanged. Strings inside the value point into the blob itself,
   laid out like pooled string literals (sentinel refcount), so they are never
   copied or freed.

   Blob: [data length:8][data][varint count][varint root tag][blocks],
   where data holds those strings and any negative or huge word, and each
   block (children first) is a byte for its word count and one for its
   refcount (larger blocks stay code), then per word:
   - a byte below 128: that number
   - 128 + tag, varint distance: the block that many blocks back, tagged
   - 192, varint offset/8: a string in data
   - 193, varint offset/8: a word in data
   - 194, varint: that number
*)
[@@@warning "-4"]

open ANF

let builderName = "Darklang.Stdlib.__Literal.__build"
let minObjects = 16

type def =
  | Block of atom list * AST.semanticType option
  | Raw of int
  | Write of tempId * int * atom
  | Tag of tempId * int
  | Alias of tempId * AST.semanticType option

let literalInt = function IntLiteral n -> Some (sizedIntToInt64 n) | _ -> None

let classify = function
  | RecordAlloc (descriptor, atoms) ->
      Some (Block (atoms, Some descriptor.valueType))
  | TupleAlloc atoms -> Some (Block (atoms, None))
  | RawAlloc size -> (
      match literalInt size with
      | Some n when n >= 16L && n <= 4096L && Int64.rem n 8L = 0L ->
          Some (Raw (Int64.to_int n))
      | _ -> None)
  | RawWriteWord (Var raw, offset, value)
  | RawSlotInit (Var raw, offset, value, _) -> (
      match literalInt offset with
      | Some n when n >= 0L && Int64.rem n 8L = 0L ->
          Some (Write (raw, Int64.to_int n, value))
      | _ -> None)
  | Prim (BitOr, Var raw, tag) -> (
      match literalInt tag with
      | Some t when t >= 0L && t < 8L -> Some (Tag (raw, Int64.to_int t))
      | _ -> None)
  | TypedAtom (Var source, typ) -> Some (Alias (source, Some typ))
  | Atom (Var source) -> Some (Alias (source, None))
  | _ -> None

let addAtomUses atom uses = match atom with Var id -> id :: uses | _ -> uses

let cexprUses cexpr =
  ANFEffects.foldCExprTempIds (fun id uses -> id :: uses) cexpr []

let rec exprUses uses = function
  | Let (_, cexpr, body) -> exprUses (cexprUses cexpr @ uses) body
  | Return atom | Jump (_, atom) -> addAtomUses atom uses
  | If (condition, yes, no) ->
      exprUses (exprUses (addAtomUses condition uses) yes) no
  | Join (_, body, continuation) -> exprUses (exprUses uses body) continuation

let rec splitLets lets = function
  | Let (id, cexpr, body) -> splitLets ((id, cexpr) :: lets) body
  | tail -> (List.rev lets, tail)

(* little-endian encoding *)
let addWord buffer value =
  for i = 0 to 7 do
    Buffer.add_char buffer
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical value (8 * i)) 0xffL)))
  done

let rec addVarint buffer value =
  if value < 128 then Buffer.add_char buffer (Char.chr value)
  else (
    Buffer.add_char buffer (Char.chr (value land 127 lor 128));
    addVarint buffer (value lsr 7))

type word = Imm of int64 | Ref of tempId * int | Str of string

(* One straight-line run of lets: which bindings are constant, and the words
   of each constant block. *)
let analyze lets tailUses =
  let defs = Hashtbl.create 64 in
  let consumers = Hashtbl.create 64 in
  List.iter
    (fun (id, cexpr) ->
      Option.iter (Hashtbl.replace defs id) (classify cexpr);
      List.iter
        (fun used -> Hashtbl.add consumers used (Some id))
        (cexprUses cexpr))
    lets;
  List.iter (fun used -> Hashtbl.add consumers used None) tailUses;
  let constant = Hashtbl.create 64 in
  Hashtbl.iter (fun id _ -> Hashtbl.replace constant id ()) defs;
  let isConstant id = Hashtbl.mem constant id in
  let atomOk = function
    | IntLiteral _ | BoolLiteral _ | UnitLiteral | StringLiteral _
    | FloatLiteral _ ->
        true
    | Var id -> (
        isConstant id
        &&
        match Hashtbl.find_opt defs id with
        | Some (Write _) -> false
        | _ -> true)
    | FuncRef _ -> false
  in
  let writesTo = Hashtbl.create 64 in
  List.iter
    (fun (id, _) ->
      match Hashtbl.find_opt defs id with
      | Some (Write (raw, offset, value)) ->
          Hashtbl.add writesTo raw (id, offset, value)
      | _ -> ())
    lets;
  let stillConstant id def =
    match def with
    | Block (atoms, _) -> List.for_all atomOk atoms
    | Write (raw, _, value) ->
        isConstant raw && atomOk value && not (Hashtbl.mem consumers id)
    | Tag (raw, _) -> (
        isConstant raw
        &&
        match Hashtbl.find_opt defs raw with
        | Some (Raw _) -> true
        | _ -> false)
    | Alias (source, _) -> atomOk (Var source)
    | Raw size ->
        let writes = Hashtbl.find_all writesTo id in
        List.for_all
          (fun consumer ->
            match Option.bind consumer (Hashtbl.find_opt defs) with
            | Some (Write (raw, _, _)) when raw = id ->
                Option.fold ~none:false ~some:isConstant consumer
            | Some (Tag (raw, _)) when raw = id -> true
            | _ -> false)
          (Hashtbl.find_all consumers id)
        && List.for_all
             (fun (write, offset, value) ->
               isConstant write && offset < size
               && (offset <> size - 8 || literalInt value = Some 1L))
             writes
        && List.exists (fun (_, offset, _) -> offset = size - 8) writes
  in
  (* uses follow definitions, so passes in order settle quickly *)
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter
      (fun (id, _) ->
        match Hashtbl.find_opt defs id with
        | Some def when isConstant id && not (stillConstant id def) ->
            Hashtbl.remove constant id;
            changed := true
        | _ -> ())
      lets
  done;
  (defs, consumers, isConstant, writesTo)

let rec valueOf defs id =
  match Hashtbl.find_opt defs id with
  | Some (Alias (source, _)) -> valueOf defs source
  | Some (Tag (raw, tag)) -> (raw, tag)
  | _ -> (id, 0)

let wordsOf defs writesTo id =
  match Hashtbl.find_opt defs id with
  | Some (Block (atoms, _)) -> atoms
  | Some (Raw size) ->
      let words = Array.make ((size / 8) - 1) (IntLiteral (Int64 0L)) in
      (* find_all lists the latest write first *)
      List.iter
        (fun (_, offset, value) ->
          if offset < size - 8 then words.(offset / 8) <- value)
        (List.rev (Hashtbl.find_all writesTo id));
      Array.to_list words
  | _ -> Crash.crash "ConstantData: not a constant block"

let atomWord defs = function
  | IntLiteral n -> Imm (sizedIntToInt64 n)
  | BoolLiteral b -> Imm (if b then 1L else 0L)
  | UnitLiteral -> Imm 0L
  | FloatLiteral f -> Imm (Int64.bits_of_float f)
  | StringLiteral s -> Str s
  | Var id ->
      let block, tag = valueOf defs id in
      Ref (block, tag)
  | FuncRef _ -> Crash.crash "ConstantData: function reference in a constant"

(* Blocks reachable from a root, children first. *)
let closure defs writesTo root =
  let seen = Hashtbl.create 64 in
  let order = ref [] in
  let rec visit block =
    if not (Hashtbl.mem seen block) then (
      Hashtbl.replace seen block ();
      List.iter
        (fun atom ->
          match atomWord defs atom with
          | Ref (child, _) -> visit child
          | _ -> ())
        (wordsOf defs writesTo block);
      order := block :: !order)
  in
  visit root;
  List.rev !order

let encode defs writesTo root rootTag blocks =
  let index = Hashtbl.create 64 in
  List.iteri (fun i block -> Hashtbl.replace index block i) blocks;
  let refcounts = Hashtbl.create 64 in
  let addRef block =
    Hashtbl.replace refcounts block
      (1 + Option.value ~default:0 (Hashtbl.find_opt refcounts block))
  in
  addRef root;
  let data = Buffer.create 1024 in
  let strings = Hashtbl.create 64 in
  let stringOffset s =
    match Hashtbl.find_opt strings s with
    | Some offset -> offset
    | None ->
        let offset = Buffer.length data in
        addWord data Int64.max_int;
        addWord data (Int64.of_int (String.length s));
        Buffer.add_string data s;
        while Buffer.length data mod 8 <> 0 do
          Buffer.add_char data '\000'
        done;
        Hashtbl.replace strings s offset;
        offset
  in
  let encoded =
    List.mapi
      (fun current block ->
        List.map
          (fun atom ->
            match atomWord defs atom with
            | Imm value when value >= 0L && value < 128L ->
                [ Int64.to_int value ]
            | Imm value when value >= 0L && value < Int64.shift_left 1L 62 ->
                [ 194; Int64.to_int value ]
            | Imm value ->
                let offset = Buffer.length data in
                addWord data value;
                [ 193; offset / 8 ]
            | Str s -> [ 192; stringOffset s / 8 ]
            | Ref (child, tag) ->
                addRef child;
                [ 128 + tag; current - Hashtbl.find index child ])
          (wordsOf defs writesTo block))
      blocks
  in
  let blob = Buffer.create (Buffer.length data + 1024) in
  addWord blob (Int64.of_int (Buffer.length data));
  Buffer.add_buffer blob data;
  addVarint blob (List.length blocks);
  addVarint blob rootTag;
  let small = ref true in
  List.iter2
    (fun block codes ->
      let words = List.length codes in
      let refcount = Hashtbl.find refcounts block in
      if words >= 128 || refcount >= 128 then small := false
      else (
        Buffer.add_char blob (Char.chr words);
        Buffer.add_char blob (Char.chr refcount));
      List.iter
        (function
          | [ small ] -> Buffer.add_char blob (Char.chr small)
          | [ kind; value ] ->
              Buffer.add_char blob (Char.chr kind);
              addVarint blob value
          | _ -> Crash.crash "ConstantData: malformed word")
        codes)
    blocks encoded;
  if !small then Some (Buffer.contents blob) else None

let rootType defs id =
  match Hashtbl.find_opt defs id with
  | Some (Block (_, typ)) | Some (Alias (_, typ)) -> typ
  | _ -> None

(* Rewrite one run of lets ending in [tail]; [fresh] numbers new temps. *)
let rewriteRun builder fresh lets tail =
  let defs, consumers, isConstant, writesTo = analyze lets (exprUses [] tail) in
  let consumedOutside id =
    List.exists
      (function None -> true | Some consumer -> not (isConstant consumer))
      (Hashtbl.find_all consumers id)
  in
  let replacements = Hashtbl.create 8 in
  List.iter
    (fun (id, _) ->
      if isConstant id && consumedOutside id then
        match (Hashtbl.find_opt defs id, rootType defs id) with
        | (Some (Write _) | Some (Raw _)), _ | _, None -> ()
        | _, Some typ ->
            let block, tag = valueOf defs id in
            let blocks = closure defs writesTo block in
            if List.length blocks >= minObjects then
              Option.iter
                (fun blob ->
                  let pointer = TempId (fresh ()) in
                  Hashtbl.replace replacements id (pointer, blob, typ))
                (encode defs writesTo block tag blocks))
    lets;
  if Hashtbl.length replacements = 0 then None
  else
    let rewritten =
      List.concat_map
        (fun (id, cexpr) ->
          match Hashtbl.find_opt replacements id with
          | Some (pointer, blob, typ) ->
              [
                (pointer, Call (builder, [ StringLiteral blob ]));
                (id, TypedAtom (Var pointer, typ));
              ]
          | None -> [ (id, cexpr) ])
        lets
    in
    (* Drop the constant bindings nothing reads any more. A write is kept
       while its block is. *)
    let removable (id, cexpr) =
      (not (Hashtbl.mem replacements id))
      && isConstant id
      && match classify cexpr with Some _ -> true | None -> false
    in
    (* What is still read: the tail's uses, every binding that can't go, and
       what a kept binding reads. A removable write reads only its value and is
       kept exactly while its block is. One walk, so a long chain of blocks
       settles in one pass rather than one round per level. *)
    let bindings = Hashtbl.create 1024 in
    let writesOn = Hashtbl.create 64 in
    List.iter
      (fun ((id, _) as binding) ->
        Hashtbl.replace bindings id binding;
        match Hashtbl.find_opt defs id with
        | Some (Write (raw, _, _)) when removable binding ->
            Hashtbl.add writesOn raw id
        | _ -> ())
      rewritten;
    let uses id =
      match Hashtbl.find_opt bindings id with
      | None -> []
      | Some ((_, cexpr) as binding) -> (
          match Hashtbl.find_opt defs id with
          | Some (Write (_, _, value)) when removable binding ->
              addAtomUses value []
          | _ -> cexprUses cexpr)
    in
    let live = Hashtbl.create 1024 in
    let rec mark = function
      | [] -> ()
      | id :: rest when Hashtbl.mem live id -> mark rest
      | id :: rest ->
          Hashtbl.replace live id ();
          mark (uses id @ Hashtbl.find_all writesOn id @ rest)
    in
    mark (exprUses [] tail);
    mark
      (List.filter_map
         (fun ((id, _) as binding) ->
           if removable binding then None else Some id)
         rewritten);
    Some
      (List.filter
         (fun ((id, _) as binding) ->
           (not (removable binding)) || Hashtbl.mem live id)
         rewritten)

let rec rewriteExpr builder fresh expr =
  let lets, tail = splitLets [] expr in
  let tail =
    match tail with
    | If (condition, yes, no) ->
        If
          ( condition,
            rewriteExpr builder fresh yes,
            rewriteExpr builder fresh no )
    | Join (parameter, body, continuation) ->
        Join
          ( parameter,
            rewriteExpr builder fresh body,
            rewriteExpr builder fresh continuation )
    | other -> other
  in
  let lets = Option.value ~default:lets (rewriteRun builder fresh lets tail) in
  List.fold_right (fun (id, cexpr) body -> Let (id, cexpr, body)) lets tail

let rewriteFunction builder (func : functionDef) =
  let next = ref (ANF_to_MIR.maxTempIdInFunction func) in
  let fresh () =
    incr next;
    !next
  in
  { func with body = rewriteExpr builder fresh func.body }

let rewriteProgram functionIds (Program (functions, main)) =
  match StringOrder.Map.find_opt builderName functionIds with
  | None -> Program (functions, main)
  | Some builder ->
      Program
        ( List.map
            (fun (func : functionDef) ->
              if func.id = builder then func else rewriteFunction builder func)
            functions,
          main )
