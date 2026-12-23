(* Emit.ml - ARM64 Emission (Encoding + Binary Generation)
   Resolves symbolic data labels into literal pools, encodes ARM64 instructions,
   and produces a platform-specific binary in a single pass. *)
type emitResult = { machineCode : ARM64.machineCode array; binary : bytes }

(* Include every emitted copy of a function and direct-call runtime helper.
   Prepared chunks retain byte offsets and call targets even when the calls
   have already been resolved inside a cached chunk or function group. *)
let functionSymbols program chunks =
  let names =
    List.fold_left
      (fun names (chunk : ARM64_Encoding.preparedChunk) ->
        StringOrder.Set.union names chunk.ARM64_Encoding.calledLabels)
      (Backend_Arm64_CodeGen.generatedProgramFunctionNames program)
      chunks
  in
  let _, symbols =
    List.fold_left
      (fun (offset, symbols) (chunk : ARM64_Encoding.preparedChunk) ->
        let symbols =
          Array.fold_left
            (fun symbols (name, relativeOffset) ->
              if StringOrder.Set.mem name names then
                (name, offset + relativeOffset) :: symbols
              else symbols)
            symbols chunk.ARM64_Encoding.codeLabels
        in
        ( offset + (4 * Array.length chunk.ARM64_Encoding.machineCodeTemplate),
          symbols ))
      (0, []) chunks
  in
  symbols

(* Resolve label refs, encode machine code, and generate a binary for the target OS *)
let emitBinary program os enableLeakCheck prepareCachedChunk
    prepareCachedChunkGroup phaseRecorder =
  let startPhase () =
    Option.map
      (fun _ -> Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6)
      phaseRecorder
  in
  let recordPhase name timer =
    match (phaseRecorder, timer) with
    | Some record, Some started ->
        record name
          ((Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6) -. started)
    | _ -> ()
  in
  let prepareTimer = startPhase () in
  let preparedChunks =
    Backend_Arm64_CodeGen.generatedProgramChunks program
    |> List.map (fun (chunk : Backend_Arm64_CodeGen.generatedChunk) ->
        let preparePart instructions =
          let prepare () = ARM64_Encoding.prepareSymbolicChunk instructions in
          match prepareCachedChunk with
          | Some cache
            when chunk.Backend_Arm64_CodeGen.reusableAcrossCompilations ->
              cache instructions prepare
          | _ -> prepare ()
        in
        match chunk.Backend_Arm64_CodeGen.instructionParts with
        | [ instructions ] -> preparePart instructions
        | instructionParts -> (
            let prepareGroup () =
              List.map preparePart instructionParts
              |> ARM64_Encoding.combinePreparedChunks
            in
            match prepareCachedChunkGroup with
            | Some cache
              when chunk.Backend_Arm64_CodeGen.reusableAcrossCompilations ->
                cache instructionParts prepareGroup
            | _ -> prepareGroup ()))
  in
  recordPhase "ARM64 Emit Chunk Preparation" prepareTimer;
  let poolTimer = startPhase () in
  let stringPool, floatPool =
    preparedChunks |> List.to_seq
    |> Seq.flat_map (fun chunk ->
        Array.to_seq chunk.ARM64_Encoding.poolLabelRefs)
    |> ARM64_Resolve.collectPoolsFromLabelRefs
  in
  recordPhase "ARM64 Emit Pool Collection" poolTimer;
  let encodingTimer = startPhase () in
  let machineCode =
    ARM64_Encoding.encodePreparedChunksWithPools preparedChunks stringPool
      floatPool os enableLeakCheck
  in
  recordPhase "ARM64 Emit Encoding" encodingTimer;
  let binaryTimer = startPhase () in
  let binary =
    match os with
    | Platform.MacOS ->
        Binary_Generation_MachO.createExecutableWithPools machineCode stringPool
          floatPool enableLeakCheck
    | Platform.Linux ->
        Backend_Arm64_Binary_Generation_ELF.createExecutableWithPools
          ~functionSymbols:(functionSymbols program preparedChunks)
          machineCode stringPool floatPool enableLeakCheck
  in
  recordPhase "ARM64 Emit Binary Assembly" binaryTimer;
  { machineCode; binary }
