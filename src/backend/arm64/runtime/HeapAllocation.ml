(*
   HeapAllocation.ml - Generate checked heap allocation and fatal allocation paths.
*)
open ARM64CodeGenTypes

let dataLabel name = Symbolic.DataLabel (Symbolic.Named name)
let stringDataLabel value = Symbolic.DataLabel (Symbolic.StringLiteral value)
let floatDataLabel value = Symbolic.DataLabel (Symbolic.FloatLiteral value)
let codeLabel name = Symbolic.CodeLabel name

(* ADR reaches only +-1 MiB, and a program's code can be bigger. *)
let loadCodeAddress dest name =
  [
    Symbolic.ADRP (dest, codeLabel name);
    Symbolic.ADD_label (dest, dest, codeLabel name);
  ]
let runtimeInstrs = Symbolic.ofARM64List
let utf8Len = String.length

let loadStringLiteralPointer destReg value =
  let labelRef = stringDataLabel value in
  [
    Symbolic.ADRP (destReg, labelRef);
    Symbolic.ADD_label (destReg, destReg, labelRef);
  ]

let generateHeapOverflowTrapBody _target =
  loadStringLiteralPointer Symbolic.X0 heapOutOfMemoryMessage
  @ [ Symbolic.B_label runtimeErrorHelperLabel ]

(* Shared non-returning error writer. X0 is a fixed-header string buffer. *)
let generateRuntimeErrorHelper ?(first = []) target =
  let syscalls = ARM64.targetSyscalls target in
  [ Symbolic.Label runtimeErrorHelperLabel ]
  @ first
  @ [
    Symbolic.BL terminalRestoreLabel;
    Symbolic.LDR (Symbolic.X2, Symbolic.X0, 8);
    Symbolic.ADD_imm (Symbolic.X1, Symbolic.X0, 16);
    Symbolic.MOVZ (Symbolic.X0, 2, 0);
    Symbolic.MOVZ
      (syscalls.ARM64.syscallRegister, syscalls.ARM64.numbers.Platform.write, 0);
    Symbolic.SVC syscalls.ARM64.svcImmediate;
    Symbolic.MOVZ (Symbolic.X0, 1, 0);
    Symbolic.MOVZ
      (syscalls.ARM64.syscallRegister, syscalls.ARM64.numbers.Platform.exit, 0);
    Symbolic.SVC syscalls.ARM64.svcImmediate;
  ]

(*
   These cold paths depend only on the target ABI. Building their immutable
   instruction lists once avoids reconstructing the same message and syscall
   sequence for every executable in a compilation session.
*)
let macOSHeapOverflowTrapBody =
  generateHeapOverflowTrapBody (ARM64.targetConfigFor Platform.MacOSARM64)

let linuxHeapOverflowTrapBody =
  generateHeapOverflowTrapBody (ARM64.targetConfigFor Platform.LinuxARM64)

let preparedHeapOverflowTrapBody target =
  match ARM64.targetOS target with
  | Platform.MacOS -> macOSHeapOverflowTrapBody
  | Platform.Linux -> linuxHeapOverflowTrapBody

let generateHeapOverflowTrapBlock body label = Symbolic.Label label :: body

let withHeapBoundsCheck overflowLabel nextPtrInstrs allocInstrs =
  [ Symbolic.LDR (Symbolic.X11, Symbolic.X27, heapEndOffset) ]
  @ nextPtrInstrs
  @ [
      Symbolic.CMP_reg (Symbolic.X14, Symbolic.X11);
      Symbolic.B_cond_label (Symbolic.HI, overflowLabel);
    ]
  @ allocInstrs

let checkedBumpAllocReg overflowLabel destReg sizeReg =
  withHeapBoundsCheck overflowLabel
    [ Symbolic.ADD_reg (Symbolic.X14, Symbolic.X28, sizeReg) ]
    [
      Symbolic.MOV_reg (destReg, Symbolic.X28);
      Symbolic.ADD_reg (Symbolic.X28, Symbolic.X28, sizeReg);
    ]

(* Blocks through freeListSize bytes live on per-size lists at X27 + size - 8.
   Larger blocks live on one address-ordered list of [next][size] headers:
   freeing merges neighbours, returns the whole pages inside a block of 64 KiB
   or more to the OS, and gives a block that reaches the heap end back to the
   bump pointer; allocation takes the first block that fits and splits off the
   rest. Each routine preserves every register but its result. *)
let blockAllocLabel = "__dark_block_alloc"
let blockFreeLabel = "__dark_block_free"
let bufferRecycleLabel = "__dark_buffer_recycle"
let blockOomLabel = "__dark_block_oom"

let save regs =
  let rec pairs offset = function
    | a :: b :: rest -> Symbolic.STP (a, b, Symbolic.SP, offset) :: pairs (offset + 16) rest
    | [ a ] -> [ Symbolic.STR (a, Symbolic.SP, offset) ]
    | [] -> []
  in
  let bytes = (List.length regs + 1) / 2 * 16 in
  (Symbolic.SUB_imm (Symbolic.SP, Symbolic.SP, bytes) :: pairs 0 regs,
   fun () ->
     let rec unpairs offset = function
       | a :: b :: rest -> Symbolic.LDP (a, b, Symbolic.SP, offset) :: unpairs (offset + 16) rest
       | [ a ] -> [ Symbolic.LDR (a, Symbolic.SP, offset) ]
       | [] -> []
     in
     unpairs 0 regs @ [ Symbolic.ADD_imm (Symbolic.SP, Symbolic.SP, bytes) ])

(* X14 = a buffer whose count just reached zero; the call keeps every register *)
let recycleBufferCall buffer =
  [
    Symbolic.STP_pre (Symbolic.X14, Symbolic.X30, Symbolic.SP, -16);
    Symbolic.MOV_reg (Symbolic.X14, buffer);
    Symbolic.BL bufferRecycleLabel;
    Symbolic.LDP_post (Symbolic.X14, Symbolic.X30, Symbolic.SP, 16);
  ]

(* count = the buffer's loaded refcount; drop one and recycle the buffer at
   zero. Branches are relative, so it fits label-free call sites. *)
let releaseBufferCount buffer count leakDec =
  let recycle = recycleBufferCall buffer in
  [
    Symbolic.SUB_imm (count, count, 1);
    Symbolic.STR (count, buffer, 0);
    Symbolic.CBNZ_offset (count, List.length recycle + List.length leakDec + 1);
  ]
  @ recycle @ leakDec

let generateBlockRoutines target =
  let module S = Symbolic in
  let syscalls = ARM64.targetSyscalls target in
  let largeHead reg =
    [ S.MOVZ (reg, largeBlockHeadOffset, 0); S.ADD_reg (reg, S.X27, reg) ]
  in
  let overClasses reg label =
    [ S.MOVZ (S.X13, freeListSize, 0); S.CMP_reg (reg, S.X13); S.B_cond_label (S.HI, label) ]
  in
  let classSlot dest size = [ S.ADD_reg (dest, S.X27, size); S.SUB_imm (dest, dest, 8) ] in
  (* X15 = aligned total size in, X14 = block out *)
  let allocSave, allocRestore = save [ S.X9; S.X10; S.X11; S.X12; S.X13 ] in
  let alloc = blockAllocLabel in
  let allocLarge = alloc ^ "_large" in
  let allocWalk = alloc ^ "_walk" in
  let allocFound = alloc ^ "_found" in
  let allocSmallRest = alloc ^ "_small_rest" in
  let allocBump = alloc ^ "_bump" in
  let allocOut = alloc ^ "_out" in
  let allocRoutine =
    [ S.Label alloc ] @ allocSave
    @ overClasses S.X15 allocLarge
    @ classSlot S.X9 S.X15
    @ [
        S.LDR (S.X14, S.X9, 0);
        S.CBZ (S.X14, allocBump);
        S.LDR (S.X10, S.X14, 0);
        S.STR (S.X10, S.X9, 0);
        S.B_label allocOut;
        S.Label allocLarge;
      ]
    @ largeHead S.X9
    @ [
        S.Label allocWalk;
        S.LDR (S.X14, S.X9, 0);
        S.CBZ (S.X14, allocBump);
        S.LDR (S.X10, S.X14, 8);
        S.CMP_reg (S.X10, S.X15);
        S.B_cond_label (S.HS, allocFound);
        S.MOV_reg (S.X9, S.X14);
        S.B_label allocWalk;
        S.Label allocFound;
        S.SUB_reg (S.X10, S.X10, S.X15);
        S.ADD_reg (S.X11, S.X14, S.X15);
        S.LDR (S.X12, S.X14, 0);
      ]
    @ overClasses S.X10 "__dark_block_alloc_split"
    @ [
        (* a remainder of total size T belongs to small class T - 8 *)
        S.Label allocSmallRest;
        S.STR (S.X12, S.X9, 0);
        S.CBZ (S.X10, allocOut);
      ]
    @ classSlot S.X12 S.X10
    @ [
        S.LDR (S.X13, S.X12, 0);
        S.STR (S.X13, S.X11, 0);
        S.STR (S.X11, S.X12, 0);
        S.B_label allocOut;
        S.Label "__dark_block_alloc_split";
        S.STR (S.X12, S.X11, 0);
        S.STR (S.X10, S.X11, 8);
        S.STR (S.X11, S.X9, 0);
        S.B_label allocOut;
        S.Label allocBump;
        S.MOV_reg (S.X14, S.X28);
        S.ADD_reg (S.X28, S.X28, S.X15);
        S.LDR (S.X9, S.X27, heapEndOffset);
        S.CMP_reg (S.X28, S.X9);
        S.B_cond_label (S.HI, blockOomLabel);
        S.Label allocOut;
      ]
    @ allocRestore () @ [ S.RET ]
  in
  (* X14 = block, X15 = aligned total size *)
  let freeSave, freeRestore =
    save [ S.X0; S.X1; S.X2; S.X8; S.X9; S.X10; S.X11; S.X12; S.X13; S.X14; S.X16 ]
  in
  let free = blockFreeLabel in
  let freeLarge = free ^ "_large" in
  let freeKeep = free ^ "_keep" in
  let freeWalk = free ^ "_walk" in
  let freePlace = free ^ "_place" in
  let freeInsert = free ^ "_insert" in
  let freeNext = free ^ "_next" in
  let freeTop = free ^ "_top" in
  let freeDone = free ^ "_done" in
  let pageMask =
    match ARM64.targetOS target with
    | Platform.MacOS -> [ S.MOVZ (S.X9, 16383, 0) ]
    | Platform.Linux ->
        let root = free ^ "_page_root" in
        let rootFound = free ^ "_page_root_found" in
        let env = free ^ "_page_env" in
        let aux = free ^ "_page_aux" in
        let known = free ^ "_page_known" in
        (* Discover AT_PAGESZ lazily, from the auxiliary vector after argv
           and envp on the kernel stack. Keep the low-bit mask in the heap
           table; a missing entry skips this advisory reclamation. *)
        [
          S.LDR (S.X9, S.X27, heapPageMaskOffset);
          S.CBNZ (S.X9, known);
          S.MOV_reg (S.X9, S.X29);
          S.Label root;
          S.LDR (S.X10, S.X9, 0);
          S.CBZ (S.X10, rootFound);
          S.MOV_reg (S.X9, S.X10);
          S.B_label root;
          S.Label rootFound;
          S.LDR (S.X10, S.X9, 16);
          S.ADD_imm (S.X9, S.X9, 32);
          S.ADD_shifted (S.X9, S.X9, S.X10, 3);
          S.Label env;
          S.LDR (S.X10, S.X9, 0);
          S.ADD_imm (S.X9, S.X9, 8);
          S.CBNZ (S.X10, env);
          S.Label aux;
          S.LDP_post (S.X10, S.X11, S.X9, 16);
          S.CBZ (S.X10, freeKeep);
          S.CMP_imm (S.X10, 6);
          S.B_cond_label (S.NE, aux);
          S.SUB_imm (S.X9, S.X11, 1);
          S.STR (S.X9, S.X27, heapPageMaskOffset);
          S.Label known;
        ]
  in
  let freeRoutine =
    [ S.Label free ] @ freeSave
    @ overClasses S.X15 freeLarge
    @ classSlot S.X9 S.X15
    @ [
        S.LDR (S.X10, S.X9, 0);
        S.STR (S.X10, S.X14, 0);
        S.STR (S.X14, S.X9, 0);
        S.B_label freeDone;
        S.Label freeLarge;
        S.MOVZ (S.X9, 1, 16);
        S.CMP_reg (S.X15, S.X9);
        S.B_cond_label (S.LO, freeKeep);
      ]
    @ pageMask
    @ [
        (* madvise(DONTNEED) only whole OS pages inside the block, after
           its header. Linux ARM64 can use 4, 16, or 64 KiB pages. *)
        S.ADD_imm (S.X0, S.X14, 16);
        S.ADD_reg (S.X0, S.X0, S.X9);
        S.BIC_reg (S.X0, S.X0, S.X9);
        S.ADD_reg (S.X1, S.X14, S.X15);
        S.BIC_reg (S.X1, S.X1, S.X9);
        S.CMP_reg (S.X1, S.X0);
        S.B_cond_label (S.LS, freeKeep);
        S.SUB_reg (S.X1, S.X1, S.X0);
        S.MOVZ (S.X2, 4, 0);
        S.MOVZ (syscalls.ARM64.syscallRegister, syscalls.ARM64.numbers.Platform.madvise, 0);
        S.SVC syscalls.ARM64.svcImmediate;
        S.Label freeKeep;
        (* X9 = link to cur (a block, or the head); X10 = link to X9, or 0 *)
      ]
    @ largeHead S.X9
    @ [
        S.MOVZ (S.X10, 0, 0);
        S.Label freeWalk;
        S.LDR (S.X11, S.X9, 0);
        S.CBZ (S.X11, freePlace);
        S.CMP_reg (S.X11, S.X14);
        S.B_cond_label (S.HS, freePlace);
        S.MOV_reg (S.X10, S.X9);
        S.MOV_reg (S.X9, S.X11);
        S.B_label freeWalk;
        S.Label freePlace;
        S.CBZ (S.X10, freeInsert);
        S.LDR (S.X12, S.X9, 8);
        S.ADD_reg (S.X13, S.X9, S.X12);
        S.CMP_reg (S.X13, S.X14);
        S.B_cond_label (S.NE, freeInsert);
        S.ADD_reg (S.X12, S.X12, S.X15);
        S.STR (S.X12, S.X9, 8);
        S.MOV_reg (S.X14, S.X9);
        S.MOV_reg (S.X9, S.X10);
        S.B_label freeNext;
        S.Label freeInsert;
        S.STR (S.X11, S.X14, 0);
        S.STR (S.X15, S.X14, 8);
        S.STR (S.X14, S.X9, 0);
        (* X14 = the block, X9 = its link, X11 = the block after it *)
        S.Label freeNext;
        S.CBZ (S.X11, freeTop);
        S.LDR (S.X12, S.X14, 8);
        S.ADD_reg (S.X13, S.X14, S.X12);
        S.CMP_reg (S.X13, S.X11);
        S.B_cond_label (S.NE, freeTop);
        S.LDR (S.X13, S.X11, 8);
        S.ADD_reg (S.X12, S.X12, S.X13);
        S.STR (S.X12, S.X14, 8);
        S.LDR (S.X13, S.X11, 0);
        S.STR (S.X13, S.X14, 0);
        S.Label freeTop;
        S.LDR (S.X12, S.X14, 8);
        S.ADD_reg (S.X13, S.X14, S.X12);
        S.CMP_reg (S.X13, S.X28);
        S.B_cond_label (S.NE, freeDone);
        S.LDR (S.X13, S.X14, 0);
        S.STR (S.X13, S.X9, 0);
        S.MOV_reg (S.X28, S.X14);
        S.Label freeDone;
      ]
    @ freeRestore () @ [ S.RET ]
  in
  (* X14 = a dead canonical String/Blob/Int buffer. Logical length is a
     conservative capacity when a producer reserved extra bytes. Raw
     retagging may expose buffers outside the arena; those stay put. *)
  let recycle = bufferRecycleLabel in
  let recycleDone = recycle ^ "_done" in
  let recycleSave, recycleRestore = save [ S.X15; S.X30; S.X13 ] in
  let maxLength = Int64.sub maxBufferBytes 16L in
  let recycleRoutine =
    [ S.Label recycle ] @ recycleSave
    @ [
        S.CMP_reg (S.X14, S.X27);
        S.B_cond_label (S.LO, recycleDone);
        S.CMP_reg (S.X14, S.X28);
        S.B_cond_label (S.HS, recycleDone);
        S.LDR (S.X15, S.X14, 8);
        S.MOVZ (S.X13, Int64.to_int (Int64.logand maxLength 0xFFFFL), 0);
        S.MOVK (S.X13, Int64.to_int (Int64.shift_right maxLength 16), 16);
        S.CMP_reg (S.X15, S.X13);
        S.B_cond_label (S.HI, recycleDone);
        S.ADD_imm (S.X15, S.X15, 23);
        S.AND_imm (S.X15, S.X15, -8L);
        S.BL blockFreeLabel;
        S.Label recycleDone;
      ]
    @ recycleRestore () @ [ S.RET ]
  in
  allocRoutine @ freeRoutine @ recycleRoutine
  @ generateHeapOverflowTrapBlock (preparedHeapOverflowTrapBody target) blockOomLabel
