(*
   X86_64_Resolve.ml - x86-64 Label Resolution and Fixup
   Resolves symbolic labels (CALL, JMP, Jcc, LEA_rip) into concrete
   relative offsets. Uses a two-pass approach:
   Pass 1: Encode all instructions to get their byte sizes, record
   label positions and fixup locations.
   Pass 2: Patch rel32 fields with correct relative offsets.
   x86-64 relative branches are offset from the END of the instruction
   (i.e., the address of the next instruction), not the start.
*)
[@@@warning "-4"]

open X86_64

(*
   A fixup records where a rel32 placeholder needs to be patched
   Byte offset in the output where the rel32 starts
   Byte offset of the instruction AFTER this one (where PC will be when executing)
   The label name this fixup targets
*)
type fixup = { patchOffset : int; nextInstrOffset : int; targetLabel : string }

(*
   Encode a list of x86-64 instructions with label resolution.
   Result of resolving and encoding
   Fixups deferred for data labels resolved after code size is known
*)
type resolveResult = {
  machineCode : bytes;
  labelPositions : int StringOrder.Map.t;
  deferredFixups : fixup list;
}

let add a b = Int32.to_int (Int32.add (Int32.of_int a) (Int32.of_int b))
let sub a b = Int32.to_int (Int32.sub (Int32.of_int a) (Int32.of_int b))

(*
   Require a code label position when downstream binary layout depends on it.
*)
let requireLabelPosition label labelPositions =
  match StringOrder.Map.find_opt label labelPositions with
  | Some offset -> Ok offset
  | None -> Error ("Missing required label: " ^ label)

(*
   Patch a signed rel32 displacement into already-encoded machine code.
*)
let patchRel32 machineCode patchOffset rel =
  Bytes.set_int32_le machineCode patchOffset (Int32.of_int rel)

type patchState = { errors : string list }

(*
   Collect every symbolic string reference in first-use order. The empty string
   is always first because runtime helpers also address that canonical buffer.
*)
let collectStringPool instructions =
  LiteralPool.createStringPool
    (Seq.cons ""
       (Seq.filter_map
          (function
            | LEA_rip (_, label) -> X86_64.tryStringLiteralValue label
            | _ -> None)
          (List.to_seq instructions)))

let stringEntrySize length = add 16 (add length 7 land lnot 7)

(*
   Resolve symbolic literal/runtime labels against the data segment layout used
   by Binary_Generation_ELF_X86_64.
*)
let dataLabelOffsets codeFileOffset codeSize
    (stringPool : LiteralPool.stringPool) =
  let dataStart = add (add codeFileOffset codeSize) 7 land lnot 7 in
  let dataEnd, literalLabels =
    Array.fold_left
      (fun (offset, labels) (value, length) ->
        let labels =
          StringOrder.Map.add (X86_64.stringLiteralLabel value) offset labels
        in
        (add offset (stringEntrySize length), labels))
      (dataStart, StringOrder.Map.empty)
      stringPool.LiteralPool.strings
  in
  let emptyOffset =
    Option.value ~default:dataStart
      (StringOrder.Map.find_opt (X86_64.stringLiteralLabel "") literalLabels)
  in
  StringOrder.Map.add "_leak_count"
    (RuntimeDataLayout.elfCounterOffset dataEnd)
    (StringOrder.Map.add "_empty_dynamic_buffer" emptyOffset literalLabels)

(*
   Returns the final machine code bytes and label positions.
   Encode every instruction once, then relax jumps: one to a label in this
   code whose displacement fits a signed byte takes the 2-byte form. Shrinking
   a jump only brings other jumps' targets closer, so jumps only ever go from
   long to short and the loop ends; a jump still long keeps its rel32.
   Then lay the code out and patch the rel32 fixups (deferring unknown labels
   for data label patching later). rel32 = target - nextInstr
*)
let resolveAndEncodeWith encode instructions =
  let instructions = Array.of_list instructions in
  let count = Array.length instructions in
  let buffer = Buffer.create 4096 in
  let starts = Array.make count 0 and sizes = Array.make count 0 in
  Array.iteri
    (fun index instr ->
      match instr with
      | Label _ -> ()
      | instr ->
          let bytes = encode instr in
          starts.(index) <- Buffer.length buffer;
          sizes.(index) <- Bytes.length bytes;
          Buffer.add_bytes buffer bytes)
    instructions;
  let encoded = Buffer.to_bytes buffer in
  let short = Array.make count false in
  let offsets = Array.make (count + 1) 0 in
  let labelIndices, duplicate =
    Array.fold_left
      (fun (labels, duplicate, index) instr ->
        match instr with
        | Label name when StringOrder.Map.mem name labels ->
            (labels, Some name, index + 1)
        | Label name -> (StringOrder.Map.add name index labels, duplicate, index + 1)
        | _ -> (labels, duplicate, index + 1))
      (StringOrder.Map.empty, None, 0)
      instructions
    |> fun (labels, duplicate, _) -> (labels, duplicate)
  in
  (* the instruction index of each jump's label in this code, or -1 *)
  let targets =
    Array.mapi
      (fun index instr ->
        match instr with
        | (JMP target | Jcc (_, target)) when sizes.(index) > 2 -> (
            match StringOrder.Map.find_opt target labelIndices with
            | Some index -> index
            | None -> -1)
        | _ -> -1)
      instructions
  in
  let layout () =
    for index = 0 to count - 1 do
      offsets.(index + 1) <-
        add offsets.(index)
          (if short.(index) then 2 else sizes.(index))
    done
  in
  let rec relax () =
    layout ();
    let changed = ref false in
    Array.iteri
      (fun index target ->
        if target >= 0 && not short.(index) then
          let start = offsets.(index) and targetOffset = offsets.(target) in
          let rel =
            if targetOffset > start then sub targetOffset offsets.(index + 1)
            else sub targetOffset (add start 2)
          in
          if rel >= -128 && rel <= 127 then (
            short.(index) <- true;
            changed := true))
      targets;
    if !changed then relax ()
  in
  if duplicate = None then relax ();
  let labelPositions =
    StringOrder.Map.map (fun index -> offsets.(index)) labelIndices
  in
  match duplicate with
  | Some name -> Error ("Duplicate label: " ^ name)
  | None ->
      let result = Bytes.create offsets.(count) in
      let deferred = ref [] in
      Array.iteri
        (fun index instr ->
          let offset = offsets.(index) and nextOffset = offsets.(index + 1) in
          if short.(index) then (
            let rel = sub offsets.(targets.(index)) nextOffset in
            let first = Bytes.get_uint8 encoded starts.(index) in
            (* E9 rel32 becomes EB rel8, 0F 80+cc rel32 becomes 70+cc rel8. *)
            let opcode =
              if first = 0xE9 then 0xEB
              else Bytes.get_uint8 encoded (starts.(index) + 1) - 0x10
            in
            Bytes.set_uint8 result offset opcode;
            Bytes.set_int8 result (add offset 1) rel)
          else (
            Bytes.blit encoded starts.(index) result offset sizes.(index);
            let patch at targetLabel =
              match StringOrder.Map.find_opt targetLabel labelPositions with
              | None ->
                  deferred :=
                    { patchOffset = add offset at; nextInstrOffset = nextOffset;
                      targetLabel }
                    :: !deferred
              | Some targetOffset ->
                  patchRel32 result (add offset at) (sub targetOffset nextOffset)
            in
            match instr with
            | CALL targetLabel | JMP targetLabel -> patch 1 targetLabel
            | Jcc (_, targetLabel) -> patch 2 targetLabel
            | LEA_rip (_, targetLabel) -> patch 3 targetLabel
            | _ -> ()))
        instructions;
      Ok
        { machineCode = result; labelPositions; deferredFixups = List.rev !deferred }

let resolveAndEncode instructions =
  resolveAndEncodeWith X86_64_Encoding.encodeInstruction instructions

let patchDataLabel dataLabels codeFileOffset machineCode (state : patchState)
    fixup =
  match StringOrder.Map.find_opt fixup.targetLabel dataLabels with
  | None ->
      { errors = ("Undefined label: " ^ fixup.targetLabel) :: state.errors }
  | Some fileOffset ->
      let targetCodeOffset = sub fileOffset codeFileOffset in
      let rel = sub targetCodeOffset fixup.nextInstrOffset in
      patchRel32 machineCode fixup.patchOffset rel;
      state

(*
   Patch deferred fixups with data label positions.
   dataLabels maps label names to file offsets. codeFileOffset is where code starts in the file.
*)
let patchDataLabels (result : resolveResult) dataLabels codeFileOffset =
  let patchState =
    List.fold_left
      (patchDataLabel dataLabels codeFileOffset result.machineCode)
      { errors = [] } result.deferredFixups
  in
  if patchState.errors = [] then Ok { result with deferredFixups = [] }
  else Error (String.concat "\n" (List.rev patchState.errors))
