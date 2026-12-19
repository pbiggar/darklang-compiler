(*
   X64Operands.ml - Materialize target operands, registers, and immediates.
   Resolve a LIR.FReg to x86-64 XMM register.
   Emit inline 8-byte-at-a-time copy of a UTF-8 byte array to heap memory.
   Stores bytes starting after the two-word dynamic-buffer header.
*)
[@@@warning "-4"]

let add a b = Int32.to_int (Int32.add (Int32.of_int a) (Int32.of_int b))
let sub a b = Int32.to_int (Int32.sub (Int32.of_int a) (Int32.of_int b))
let mul a b = Int32.to_int (Int32.mul (Int32.of_int a) (Int32.of_int b))
let syscalls = Platform.linuxX86_64SyscallNumbers

let physName = function
  | LIR.X0 -> "X0"
  | LIR.X1 -> "X1"
  | LIR.X2 -> "X2"
  | LIR.X3 -> "X3"
  | LIR.X4 -> "X4"
  | LIR.X5 -> "X5"
  | LIR.X6 -> "X6"
  | LIR.X7 -> "X7"
  | LIR.X8 -> "X8"
  | LIR.X9 -> "X9"
  | LIR.X10 -> "X10"
  | LIR.X11 -> "X11"
  | LIR.X12 -> "X12"
  | LIR.X13 -> "X13"
  | LIR.X14 -> "X14"
  | LIR.X15 -> "X15"
  | LIR.X16 -> "X16"
  | LIR.X17 -> "X17"
  | LIR.X19 -> "X19"
  | LIR.X20 -> "X20"
  | LIR.X21 -> "X21"
  | LIR.X22 -> "X22"
  | LIR.X23 -> "X23"
  | LIR.X24 -> "X24"
  | LIR.X25 -> "X25"
  | LIR.X26 -> "X26"
  | LIR.X27 -> "X27"
  | LIR.X29 -> "X29"
  | LIR.X30 -> "X30"
  | LIR.SP -> "SP"

let invalidX64PhysRegReason = function
  | LIR.X22 -> Some "X22 maps to the x64 heap pointer runtime register"
  | LIR.X23 -> Some "X23 maps to the x64 free-list runtime register"
  | (LIR.X24 | LIR.X25 | LIR.X26) as reg ->
      Some (physName reg ^ " has no allocatable x64 register mapping")
  | LIR.X27 -> Some "X27 is reserved runtime state and cannot be lowered on x64"
  | LIR.X0 | LIR.X1 | LIR.X2 | LIR.X3 | LIR.X4 | LIR.X5 | LIR.X6 | LIR.X7
  | LIR.X8 | LIR.X9 | LIR.X10 | LIR.X11 | LIR.X12 | LIR.X13 | LIR.X14 | LIR.X15
  | LIR.X16 | LIR.X17 | LIR.X19 | LIR.X20 | LIR.X21 | LIR.X29 | LIR.X30 | LIR.SP
    ->
      None

(*
   Map LIR.PhysReg to x86-64 register
   Return value
   Arg 1
   Arg 2
   Arg 3 (NOT RDX — RDX is reserved for IDIV)
   Arg 4
   Arg 5
   Arg 6 / caller-saved
   Caller-saved (only used when IDIV isn't active)
   Scratch
   Scratch (shared)
   Callee-saved 1
   Callee-saved 2
   Callee-saved 3
   Frame pointer
   Link register (not applicable on x86_64)
*)
let lirRegToX86 = function
  | LIR.X0 -> X86_64.RAX
  | LIR.X1 -> X86_64.RDI
  | LIR.X2 -> X86_64.RSI
  | LIR.X3 -> X86_64.RCX
  | LIR.X4 -> X86_64.R8
  | LIR.X5 -> X86_64.R9
  | LIR.X6 -> X86_64.R10
  | LIR.X7 -> X86_64.RDX
  | LIR.X8 -> X86_64.R11
  | LIR.X9 -> X86_64.R11
  | LIR.X10 -> X86_64.R11
  | LIR.X11 -> X86_64.R11
  | LIR.X12 -> X86_64.R11
  | LIR.X13 -> X86_64.R11
  | LIR.X14 -> X86_64.R11
  | LIR.X15 -> X86_64.R11
  | LIR.X16 -> X86_64.R11
  | LIR.X17 -> X86_64.R11
  | LIR.X19 -> X86_64.RBX
  | LIR.X20 -> X86_64.R12
  | LIR.X21 -> X86_64.R13
  | LIR.X29 -> X86_64.RBP
  | LIR.X30 -> X86_64.RAX
  | LIR.SP -> X86_64.RSP
  | (LIR.X22 | LIR.X23 | LIR.X24 | LIR.X25 | LIR.X26 | LIR.X27) as reg ->
      Crash.crash ("lirRegToX86: invalid x64 physical register " ^ physName reg)

let resolvePhysReg context reg =
  match invalidX64PhysRegReason reg with
  | Some reason ->
      Error
        (context ^ ": invalid x64 physical register " ^ physName reg ^ ": "
       ^ reason)
  | None -> Ok (lirRegToX86 reg)

(*
   Map LIR.FReg to x86-64 XMM register
*)
let lirFRegToX86 = function
  | LIR.D0 -> X86_64.XMM0
  | LIR.D1 -> X86_64.XMM1
  | LIR.D2 -> X86_64.XMM2
  | LIR.D3 -> X86_64.XMM3
  | LIR.D4 -> X86_64.XMM4
  | LIR.D5 -> X86_64.XMM5
  | LIR.D6 -> X86_64.XMM6
  | LIR.D7 -> X86_64.XMM7
  | LIR.D8 -> X86_64.XMM8
  | LIR.D9 -> X86_64.XMM9
  | LIR.D10 -> X86_64.XMM10
  | LIR.D11 -> X86_64.XMM11
  | LIR.D12 -> X86_64.XMM12
  | LIR.D13 -> X86_64.XMM13
  | LIR.D14 -> X86_64.XMM14
  | LIR.D15 -> X86_64.XMM15

let[@warning "-32"] resolveFreg = function
  | LIR.FPhysical fp -> Ok (lirFRegToX86 fp)
  | LIR.FVirtual id ->
      Error
        (Printf.sprintf
           "Unresolved virtual float register f%d in x86-64 codegen" id)

(*
   Resolve a LIR.Reg (Physical or Virtual) to x86-64 register.
*)
let resolveReg = function
  | LIR.Physical phys -> resolvePhysReg "resolveReg" phys
  | LIR.Virtual id ->
      Error
        (Printf.sprintf "Unresolved virtual register v%d in x86-64 codegen" id)

(*
   Load a 64-bit immediate into a register.
*)
let loadImm64 dest value =
  if value = 0L then [ X86_64.XOR_reg (dest, dest) ]
  else if
    value >= Int64.of_int32 Int32.min_int
    && value <= Int64.of_int32 Int32.max_int
  then [ X86_64.MOV_imm32 (dest, Int64.to_int32 value) ]
  else [ X86_64.MOV_imm (dest, value) ]

(*
   Scratch register for temporaries in codegen
*)
let scratch = X86_64.R11

let arithmeticTempExcluding excluded =
  let candidates =
    [
      X86_64.R11;
      X86_64.RCX;
      X86_64.R10;
      X86_64.RAX;
      X86_64.RDX;
      X86_64.RDI;
      X86_64.RSI;
      X86_64.R8;
      X86_64.R9;
      X86_64.RBX;
      X86_64.R12;
      X86_64.R13;
    ]
  in
  match
    List.find_opt
      (fun candidate -> not (List.mem candidate excluded))
      candidates
  with
  | Some temp -> temp
  | None ->
      Crash.crash "x64 arithmetic lowering could not find a temporary register"

let allFloatRegs =
  [
    X86_64.XMM0;
    X86_64.XMM1;
    X86_64.XMM2;
    X86_64.XMM3;
    X86_64.XMM4;
    X86_64.XMM5;
    X86_64.XMM6;
    X86_64.XMM7;
    X86_64.XMM8;
    X86_64.XMM9;
    X86_64.XMM10;
    X86_64.XMM11;
    X86_64.XMM12;
    X86_64.XMM13;
    X86_64.XMM14;
    X86_64.XMM15;
  ]

(*
   Borrow an XMM register for a short lowering sequence without reserving one
   globally from allocation. The 16-byte slot preserves stack alignment.
*)
let withPreservedFloatScratch excluded build =
  let temp =
    match
      List.find_opt
        (fun candidate -> not (List.mem candidate excluded))
        allFloatRegs
    with
    | Some temp -> temp
    | None -> Crash.crash "x64 float lowering has no scratch register"
  in
  [
    X86_64.SUB_imm (X86_64.RSP, 16l); X86_64.MOVSD_store (X86_64.RSP, 0l, temp);
  ]
  @ build temp
  @ [
      X86_64.MOVSD_load (temp, X86_64.RSP, 0l); X86_64.ADD_imm (X86_64.RSP, 16l);
    ]

(*
   Heap bump pointer register (codegen-internal, reserved; not allocatable).
*)
let heapPtr = X86_64.R14

(*
   Free list base register (codegen-internal, reserved; not allocatable).
*)
let freeListBase = X86_64.R15

(*
   Size of free list heads area (1024 size classes × 8 bytes = 8192 bytes).
   TLS arithmetic and record buffers regularly exceed the old 256-byte bound.
*)
let freeListSize = 8192

(* Large canonical buffers retain their aligned size in the dead header and
   form a separate exact-size list, without an arena-sized head table. *)
let largeBufferHeadOffset = freeListSize

(*
   The process table is raw runtime state, not a managed allocation. Keeping
   it at a fixed address avoids aliasing a free-list head in batched programs.
*)
let processTableOffset = add largeBufferHeadOffset 8
let processTableSize = 4096

(* Stdin state: the reader's, then the terminal's (TerminalState). *)
let stdinStateOffset = processTableOffset + processTableSize
let stdinStateSize = TerminalState.offset + TerminalState.size

(*
   Max payload size class for free list reuse (freeListSize - 8)
*)
let maxFreeListPayload = sub freeListSize 8

let[@warning "-32"] emitStringByteCopy valueReg destReg strBytes =
  let len = Bytes.length strBytes in
  if len = 0 then []
  else
    let chunks = add len 7 / 8 in
    List.init (max 0 chunks) (fun i ->
        let offset = add 16 (mul i 8) in
        let chunkLen = min 8 (sub len (mul i 8)) in
        let value =
          List.fold_left
            (fun acc j ->
              let byteIdx = add (mul i 8) j in
              if byteIdx < Bytes.length strBytes then
                Int64.logor acc
                  (Int64.shift_left
                     (Int64.of_int (Char.code (Bytes.get strBytes byteIdx)))
                     (j * 8))
              else acc)
            0L
            (List.init (max 0 chunkLen) Fun.id)
        in
        loadImm64 valueReg value
        @ [ X86_64.MOV_store (destReg, Int32.of_int offset, valueReg) ])
    |> List.concat

(*
   Load a string from the executable's immutable literal pool.
*)
let emitStringLiteral destReg value =
  [ X86_64.LEA_rip (destReg, X86_64.stringLiteralLabel value) ]

(*
   File-operation path buffers use the canonical static buffer layout.
*)
let emitStringLiteralNoRefCount = emitStringLiteral

(* Address space reserved for the heap, and so its limit: a runaway program
   stops here instead of taking the machine. Pages cost memory only once
   touched; start-up halves the request until the system grants it. *)
let heapReserveBytes = Int64.shift_left 1L 32

(* Sizes compared with 32-bit immediates; larger buffers are never recycled. *)
let maxBufferBytes = 0x7FFF0000L

(* The runtime table keeps the end of the granted reservation. *)
let heapEndOffset = stdinStateOffset + stdinStateSize + 8192
let heapStartOffset = heapEndOffset + 8
let loadHeapEnd reg = X86_64.MOV_load (reg, freeListBase, Int32.of_int heapEndOffset)

(*
   Generate x86-64 write(fd, buf, len) syscall
*)
let genWriteSyscall =
  loadImm64 X86_64.RAX (Int64.of_int syscalls.Platform.write)
  @ [ X86_64.SYSCALL ]

(*
   Write a small compile-time byte sequence to stdout from a balanced stack
   buffer. The generated syscall may clobber RAX, RCX, and R11.
*)
let genPrintChars bytes =
  let len = List.length bytes in
  if len = 0 then []
  else
    let padded = mul (add len 7 / 8) 8 in
    let paddedBytes = bytes @ List.init (sub padded len) (fun _ -> '\000') in
    let rec chunks acc = function
      | [] -> List.rev acc
      | values ->
          let rec take n kept rest =
            if n = 0 then (List.rev kept, rest)
            else
              match rest with
              | [] -> (List.rev kept, [])
              | x :: xs -> take (n - 1) (x :: kept) xs
          in
          let chunk, rest = take 8 [] values in
          chunks (chunk :: acc) rest
    in
    let pushes =
      chunks [] paddedBytes |> List.rev
      |> List.concat_map (fun chunk ->
          let value =
            List.mapi
              (fun index value ->
                Int64.shift_left (Int64.of_int (Char.code value)) (index * 8))
              chunk
            |> List.fold_left Int64.logor 0L
          in
          loadImm64 scratch value @ [ X86_64.PUSH scratch ])
    in
    pushes
    @ [
        X86_64.MOV_imm32 (X86_64.RDI, 1l);
        X86_64.MOV_reg (X86_64.RSI, X86_64.RSP);
      ]
    @ loadImm64 X86_64.RDX (Int64.of_int len)
    @ genWriteSyscall
    @ [ X86_64.ADD_imm (X86_64.RSP, Int32.of_int padded) ]

(*
   Generate x86-64 exit(code) syscall.
   Exit code must already be in RDI.
*)
let genExitSyscall =
  loadImm64 X86_64.RAX (Int64.of_int syscalls.Platform.exit)
  @ [ X86_64.SYSCALL ]

(*
   Label for shared OOM handler (set per-program, not per-function)
*)
let oomHandlerLabel = "__heap_oom"
let runtimeErrorHandlerLabel = "__dark_runtime_error"

(* X64Process.generateTerminalRuntime: the terminal back as the program found
   it, before an exit or an error message. Preserves every register. *)
let terminalRestoreLabel = "__dark_terminal_restore"

(*
   Generate a jump to the shared OOM handler
*)
let genOomJump () = [ X86_64.JMP oomHandlerLabel ]

(*
   Generate the shared OOM handler code (placed once at end of program)
*)
let genOomHandler () =
  [ X86_64.Label oomHandlerLabel ]
  @ emitStringLiteral X86_64.R8 "Out of heap memory\n"
  @ [ X86_64.JMP runtimeErrorHandlerLabel ]

(*
   Shared non-returning writer for canonical error-string buffers in R8.
   [first] runs before the message and must preserve R8.
*)
let genRuntimeErrorHandler ?(first = []) () =
  [ X86_64.Label runtimeErrorHandlerLabel ]
  @ first
  @ [ X86_64.CALL terminalRestoreLabel ]
  @ [
    X86_64.MOV_load (X86_64.RDX, X86_64.R8, 8l);
    X86_64.LEA (X86_64.RSI, X86_64.R8, 16l);
    X86_64.MOV_imm32 (X86_64.RDI, 2l);
  ]
  @ genWriteSyscall @ loadImm64 X86_64.RDI 1L @ genExitSyscall

(*
   Mutable counter for generating unique labels within a compilation
*)
let labelCounter = ref 0

let freshLabel prefix =
  labelCounter := add !labelCounter 1;
  Printf.sprintf "__%s_%d" prefix !labelCounter

(* Blocks over freeListSize live on one address-ordered list of
   [next][size] headers. Freeing merges neighbours and gives a block that
   reaches the heap end back to the bump pointer; allocation takes the first
   block that fits and splits off the rest. Both preserve every register. *)
let largeAllocLabel = "__dark_large_alloc"
let largeFreeLabel = "__dark_large_free"

(* Free blocks of at least this size return their interior pages. *)
let largeReleaseBytes = 65536l

let genLargeBlockRoutines () =
  let module X = X86_64 in
  let allocSaved = [ X.RAX; X.RCX; X.RDX; X.RSI; X.RDI; X.R8 ] in
  let freeSaved = allocSaved @ [ X.R9; X.R11 ] in
  let save saved = List.map (fun r -> X.PUSH r) saved in
  let restore saved = List.rev_map (fun r -> X.POP r) saved in
  let argument saved index =
    Int32.of_int ((List.length saved * 8) + 8 + (index * 8))
  in
  let head = Int32.of_int largeBufferHeadOffset in
  let allocWalk = largeAllocLabel ^ "_walk" in
  let allocFound = largeAllocLabel ^ "_found" in
  let allocSmallRest = largeAllocLabel ^ "_small_rest" in
  let allocBump = largeAllocLabel ^ "_bump" in
  let allocOut = largeAllocLabel ^ "_out" in
  let freeKeep = largeFreeLabel ^ "_keep" in
  let freeWalk = largeFreeLabel ^ "_walk" in
  let freePlace = largeFreeLabel ^ "_place" in
  let freeInsert = largeFreeLabel ^ "_insert" in
  let freeNext = largeFreeLabel ^ "_next" in
  let freeTop = largeFreeLabel ^ "_top" in
  let freeDone = largeFreeLabel ^ "_done" in
  (* [rsp+arg 0] = aligned size in, block out *)
  [ X.Label largeAllocLabel ]
  @ save allocSaved
  @ [
      X.MOV_load (X.RSI, X.RSP, argument allocSaved 0);
      X.LEA (X.R8, freeListBase, head);
      X.Label allocWalk;
      X.MOV_load (X.RAX, X.R8, 0l);
      X.TEST_reg (X.RAX, X.RAX);
      X.Jcc (X.EQ, allocBump);
      X.MOV_load (X.RCX, X.RAX, 8l);
      X.CMP_reg (X.RCX, X.RSI);
      X.Jcc (X.AE, allocFound);
      X.MOV_reg (X.R8, X.RAX);
      X.JMP allocWalk;
      X.Label allocFound;
      X.SUB_reg (X.RCX, X.RSI);
      X.MOV_reg (X.RDI, X.RAX);
      X.ADD_reg (X.RDI, X.RSI);
      X.MOV_load (X.RDX, X.RAX, 0l);
      X.CMP_imm (X.RCX, Int32.of_int freeListSize);
      X.Jcc (X.BE, allocSmallRest);
      X.MOV_store (X.RDI, 0l, X.RDX);
      X.MOV_store (X.RDI, 8l, X.RCX);
      X.MOV_store (X.R8, 0l, X.RDI);
      X.JMP allocOut;
      (* A remainder of total size T belongs to small class T - 8. *)
      X.Label allocSmallRest;
      X.MOV_store (X.R8, 0l, X.RDX);
      X.TEST_reg (X.RCX, X.RCX);
      X.Jcc (X.EQ, allocOut);
      X.LEA (X.RDX, freeListBase, -8l);
      X.ADD_reg (X.RDX, X.RCX);
      X.MOV_load (X.RCX, X.RDX, 0l);
      X.MOV_store (X.RDI, 0l, X.RCX);
      X.MOV_store (X.RDX, 0l, X.RDI);
      X.JMP allocOut;
      X.Label allocBump;
      X.MOV_reg (X.RAX, heapPtr);
      X.ADD_reg (heapPtr, X.RSI);
      loadHeapEnd X.RCX;
      X.CMP_reg (heapPtr, X.RCX);
      X.Jcc (X.A, oomHandlerLabel);
      X.Label allocOut;
      X.MOV_store (X.RSP, argument allocSaved 0, X.RAX);
    ]
  @ restore allocSaved @ [ X.RET ]
  (* [rsp+arg 0] = aligned size, [rsp+arg 1] = block *)
  @ [ X.Label largeFreeLabel ]
  @ save freeSaved
  @ [
      X.MOV_load (X.RDI, X.RSP, argument freeSaved 1);
      X.MOV_load (X.RSI, X.RSP, argument freeSaved 0);
      X.CMP_imm (X.RSI, largeReleaseBytes);
      X.Jcc (X.B, freeKeep);
      (* madvise(DONTNEED) the whole pages after the header *)
      X.MOV_reg (X.R8, X.RDI);
      X.MOV_reg (X.R9, X.RSI);
      X.ADD_imm (X.RDI, 4111l);
      X.AND_imm (X.RDI, -4096l);
      X.MOV_reg (X.RSI, X.R8);
      X.ADD_reg (X.RSI, X.R9);
      X.AND_imm (X.RSI, -4096l);
      X.SUB_reg (X.RSI, X.RDI);
      X.MOV_imm32 (X.RDX, 4l);
    ]
  @ loadImm64 X.RAX (Int64.of_int syscalls.Platform.madvise)
  @ [
      X.SYSCALL;
      X.MOV_reg (X.RDI, X.R8);
      X.MOV_reg (X.RSI, X.R9);
      X.Label freeKeep;
      (* R8 = link to cur (a block, or the head); R9 = link to R8, or 0 *)
      X.LEA (X.R8, freeListBase, head);
      X.XOR_reg (X.R9, X.R9);
      X.Label freeWalk;
      X.MOV_load (X.RAX, X.R8, 0l);
      X.TEST_reg (X.RAX, X.RAX);
      X.Jcc (X.EQ, freePlace);
      X.CMP_reg (X.RAX, X.RDI);
      X.Jcc (X.AE, freePlace);
      X.MOV_reg (X.R9, X.R8);
      X.MOV_reg (X.R8, X.RAX);
      X.JMP freeWalk;
      X.Label freePlace;
      X.TEST_reg (X.R9, X.R9);
      X.Jcc (X.EQ, freeInsert);
      X.MOV_load (X.RCX, X.R8, 8l);
      X.MOV_reg (X.RDX, X.R8);
      X.ADD_reg (X.RDX, X.RCX);
      X.CMP_reg (X.RDX, X.RDI);
      X.Jcc (X.NE, freeInsert);
      X.ADD_reg (X.RCX, X.RSI);
      X.MOV_store (X.R8, 8l, X.RCX);
      X.MOV_reg (X.RDI, X.R8);
      X.MOV_reg (X.R8, X.R9);
      X.JMP freeNext;
      X.Label freeInsert;
      X.MOV_store (X.RDI, 0l, X.RAX);
      X.MOV_store (X.RDI, 8l, X.RSI);
      X.MOV_store (X.R8, 0l, X.RDI);
      (* RDI = the block, R8 = its link, RAX = the block after it *)
      X.Label freeNext;
      X.TEST_reg (X.RAX, X.RAX);
      X.Jcc (X.EQ, freeTop);
      X.MOV_load (X.RCX, X.RDI, 8l);
      X.MOV_reg (X.RDX, X.RDI);
      X.ADD_reg (X.RDX, X.RCX);
      X.CMP_reg (X.RDX, X.RAX);
      X.Jcc (X.NE, freeTop);
      X.MOV_load (X.RDX, X.RAX, 8l);
      X.ADD_reg (X.RCX, X.RDX);
      X.MOV_store (X.RDI, 8l, X.RCX);
      X.MOV_load (X.RDX, X.RAX, 0l);
      X.MOV_store (X.RDI, 0l, X.RDX);
      X.Label freeTop;
      X.MOV_load (X.RCX, X.RDI, 8l);
      X.MOV_reg (X.RDX, X.RDI);
      X.ADD_reg (X.RDX, X.RCX);
      X.CMP_reg (X.RDX, heapPtr);
      X.Jcc (X.NE, freeDone);
      X.MOV_load (X.RDX, X.RDI, 0l);
      X.MOV_store (X.R8, 0l, X.RDX);
      X.MOV_reg (heapPtr, X.RDI);
      X.Label freeDone;
    ]
  @ restore freeSaved @ [ X.RET ]

(* A dead canonical String/Blob/Int buffer can enter the same size classes as raw and
   fixed-block allocations. Logical length is a conservative capacity when a
   producer reserved extra bytes. Preserve every temporary: callers include
   iterative list destruction and nested record/closure release helpers. *)
let genSizedRecycle pointer loadSize =
  let count = if pointer = X86_64.RCX then X86_64.RAX else X86_64.RCX in
  let slot = if pointer = X86_64.RDX then X86_64.RSI else X86_64.RDX in
  let doneLabel = freshLabel "buffer_recycle_done" in
  let largeLabel = freshLabel "buffer_recycle_large" in
  [
    X86_64.PUSH count;
    X86_64.PUSH slot;
    (* Raw retagging may also expose buffers outside this arena. Those must not
       become allocator entries; ownership accounting remains independent. *)
    X86_64.CMP_reg (pointer, freeListBase);
    X86_64.Jcc (X86_64.LT, doneLabel);
    X86_64.CMP_reg (pointer, heapPtr);
    X86_64.Jcc (X86_64.GE, doneLabel);
  ]
  @ loadSize count doneLabel
  @ [
      X86_64.CMP_imm (count, 1l);
      X86_64.Jcc (X86_64.LT, doneLabel);
      X86_64.CMP_imm (count, Int64.to_int32 maxBufferBytes);
      X86_64.Jcc (X86_64.GT, doneLabel);
      (* Aligned allocation = roundUp(size, 8); class excludes 8 bytes. *)
      X86_64.ADD_imm (count, 7l);
      X86_64.AND_imm (count, -8l);
      X86_64.CMP_imm (count, Int32.of_int freeListSize);
      X86_64.Jcc (X86_64.GT, largeLabel);
      X86_64.SUB_imm (count, 8l);
      X86_64.MOV_reg (slot, freeListBase);
      X86_64.ADD_reg (slot, count);
      X86_64.MOV_load (count, slot, 0l);
      X86_64.MOV_store (pointer, 0l, count);
      X86_64.MOV_store (slot, 0l, pointer);
      X86_64.JMP doneLabel;
      X86_64.Label largeLabel;
      X86_64.PUSH pointer;
      X86_64.PUSH count;
      X86_64.CALL largeFreeLabel;
      X86_64.ADD_imm (X86_64.RSP, 16l);
      X86_64.Label doneLabel;
      X86_64.POP slot;
      X86_64.POP count;
    ]

let genBufferRecycleInline pointer =
  genSizedRecycle pointer (fun count doneLabel ->
      [
        X86_64.MOV_load (count, pointer, 8l);
        X86_64.CMP_imm (count, 0l);
        X86_64.Jcc (X86_64.LT, doneLabel);
        X86_64.CMP_imm (count, Int64.to_int32 (Int64.sub maxBufferBytes 16L));
        X86_64.Jcc (X86_64.GT, doneLabel);
        X86_64.ADD_imm (count, 16l);
      ])

(* one shared copy: inlined, it was most of the code of every release. The
   pointer goes on the stack so the routine preserves every register. *)
let bufferRecycleLabel = "__dark_buffer_recycle"

let genBufferRecycle pointer =
  [
    X86_64.PUSH pointer;
    X86_64.CALL bufferRecycleLabel;
    X86_64.ADD_imm (X86_64.RSP, 8l);
  ]

let genBufferRecycleRoutine () =
  [
    X86_64.Label bufferRecycleLabel;
    X86_64.PUSH scratch;
    X86_64.MOV_load (scratch, X86_64.RSP, 16l);
  ]
  @ genBufferRecycleInline scratch
  @ [ X86_64.POP scratch; X86_64.RET ]

let genRawRecycle pointer size =
  genSizedRecycle pointer (fun count _ -> [ X86_64.MOV_reg (count, size) ])
