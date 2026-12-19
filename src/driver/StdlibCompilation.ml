(* StdlibCompilation.ml - Build reusable standard-library functions and concrete specializations. *)
[@@@warning "-4"]

module X = CompilationContexts
module P = SourcePreparation
module M = StringOrder.Map
module S = StringOrder.Set
module K = SpecializationIdentity.SpecMap
module F = SpecializationIdentity.FunctionSet
module Specs = SpecializationIdentity.SpecSet

let ( let* ) = Result.bind

(* Parse embedded sources, each with its per-item compiler annotations. *)
let parseEmbedded files =
  let* reasons =
    CompilerAnnotations.parseReasons EmbeddedStdlib.compilerReasons
  in
  let* sidecar =
    CompilerAnnotations.parseSidecar EmbeddedStdlib.upstreamAnnotations
  in
  let load (filename, text) =
    SourceInventory.parse
      ~annotations:(CompilerAnnotations.forSource sidecar filename)
      ~reasons
      (ContentEncoding.decodeContent None text)
    |> Result.map_error (fun error ->
        "Error parsing " ^ filename ^ ": " ^ error)
    |> Result.map (fun source -> (filename, source))
  in
  ResultList.traverse load files

let upstreamLibrary includeTests =
  List.filter
    (fun (path, _) -> includeTests || not (Text.contains path "/tests/"))
    EmbeddedStdlib.upstreamSources

(* Which imported declarations darkc compiles, worked out once per process
   over the library and its test helpers. *)
let computed =
  lazy
    (let upstream = upstreamLibrary true in
     let* sources = parseEmbedded (upstream @ EmbeddedStdlib.sources) in
     UpstreamSelection.compute
       ~check:(fun ?only units ->
         Result.map ignore
           (WrittenChecking.checkSourceUnitsWithBase ?only None true false units))
       ~roots:(List.map fst upstream)
       ~supplements:(List.map fst EmbeddedStdlib.sources)
       sources)

let selection () = Lazy.force computed

let parseSelected decisions files =
  let* decisions =
    match decisions with Some decisions -> Ok decisions | None -> selection ()
  in
  let* sources = parseEmbedded files in
  Ok (List.map (UpstreamSelection.annotate decisions) sources)

(* Parse the embedded standard-library sources, including Unicode tables.
   Returns validated interpreter source units in declaration order, and the
   `__` names dark's own sources declare: those stay callable from user code,
   while `__` names only darkc's sources declare stay internal. *)
let loadStdlib ?decisions includeTests =
  let upstream = upstreamLibrary includeTests in
  let* sources = parseSelected decisions (upstream @ EmbeddedStdlib.sources) in
  let* selected =
    SourceSelection.select ~context:SourceContracts.emptyContext
      ~roots:(List.map fst upstream)
      ~supplements:(List.map fst EmbeddedStdlib.sources)
      ~sources
  in
  let darkInternals =
    sources
    |> List.filter (fun (path, _) -> List.mem_assoc path upstream)
    |> List.concat_map (fun (path, source) -> SourceSelection.nodes path source)
    |> List.map (fun (node : SourceSelection.node) -> node.SourceSelection.name)
    |> List.filter (fun name ->
        List.exists
          (String.starts_with ~prefix:"__")
          (String.split_on_char '.' name))
    |> S.of_list
  in
  Ok (List.map snd selected.SourceSelection.units, darkInternals)

(* The `Builtin.<name>` fns the upstream library calls only from items the
   compiler compiles, without the prefix: items it selects as written, whose
   call compiles, and items it declares itself instead. A program that reaches
   one through the library compiles. *)
let upstreamBuiltins ?decisions () =
  let* upstream = parseSelected decisions (upstreamLibrary false) in
  let* own = parseEmbedded EmbeddedStdlib.sources in
  let nodes sources =
    List.concat_map
      (fun (path, source) -> SourceSelection.nodes path source)
      sources
  in
  let identity (node : SourceSelection.node) =
    SourceSelection.kind node.SourceSelection.declaration
    ^ ":" ^ node.SourceSelection.name
  in
  let declared = StringOrder.Set.of_list (List.map identity (nodes own)) in
  let selected (node : SourceSelection.node) =
    match node.SourceSelection.disposition with
    | CompilerAnnotations.Run -> true
    | CompilerAnnotations.ErrorMessage _ | CompilerAnnotations.Blocked _
    | CompilerAnnotations.Excluded _ | CompilerAnnotations.Replace _
    | CompilerAnnotations.Xfail _ ->
        false
  in
  let bodies = function
    | WrittenTypes.DFunction fn -> [ fn.WrittenTypes.body ]
    | WrittenTypes.DValue value -> [ value.WrittenTypes.body ]
    | WrittenTypes.DImpl impl ->
        List.map
          (function
            | WrittenTypes.IMethod fn -> fn.WrittenTypes.body
            | WrittenTypes.IAlias value -> value.WrittenTypes.body)
          impl.WrittenTypes.members
    | WrittenTypes.DModule _ | WrittenTypes.DType _ | WrittenTypes.DTrait _
    | WrittenTypes.DExpr _ | WrittenTypes.DAssertion _ | WrittenTypes.DTest _ ->
        []
  in
  let calls =
    nodes upstream
    |> List.concat_map (fun (node : SourceSelection.node) ->
        List.concat_map WrittenSource.expressionNames
          (bodies node.SourceSelection.declaration)
        |> List.filter_map (fun name ->
            match String.split_on_char '.' name with
            | [ "Builtin"; fn ] -> Some (fn, node)
            | _ -> None))
  in
  let callers fn =
    List.filter_map
      (fun (called, node) -> if called = fn then Some node else None)
      calls
  in
  List.map fst calls |> List.sort_uniq compare
  |> List.filter (fun fn ->
      List.exists selected (callers fn)
      || List.for_all
           (fun node -> StringOrder.Set.mem (identity node) declared)
           (callers fn))
  |> Result.ok

(* The fns and vals of the selected library, by name, without building it. *)
let selectedNames ?decisions () =
  let upstream = upstreamLibrary false in
  let* sources = parseSelected decisions (upstream @ EmbeddedStdlib.sources) in
  let* selected =
    SourceSelection.choose ~checkContracts:false
      ~context:SourceContracts.emptyContext ~roots:(List.map fst upstream)
      ~supplements:(List.map fst EmbeddedStdlib.sources)
      ~sources
  in
  selected.SourceSelection.chosen
  |> List.filter_map (fun (node : SourceSelection.node) ->
      match node.SourceSelection.declaration with
      | WrittenTypes.DFunction _ | WrittenTypes.DValue _ ->
          Some node.SourceSelection.name
      | WrittenTypes.DType _ | WrittenTypes.DTrait _ | WrittenTypes.DImpl _
      | WrittenTypes.DModule _ | WrittenTypes.DTest _
      | WrittenTypes.DAssertion _ | WrittenTypes.DExpr _ ->
          None)
  |> Result.ok

(* The methods of the compiler's own traits, as `<trait>.<method>`. *)
let traitMethods () =
  let* own = parseEmbedded EmbeddedStdlib.sources in
  own
  |> List.concat_map (fun (path, source) -> SourceSelection.nodes path source)
  |> List.concat_map (fun (node : SourceSelection.node) ->
      match node.SourceSelection.declaration with
      | WrittenTypes.DTrait trait_ ->
          List.map
            (fun (method_ : WrittenTypes.traitMethodDecl) ->
              node.SourceSelection.name ^ "."
              ^ method_.WrittenTypes.name.WrittenTypes.name)
            trait_.WrittenTypes.methods
      | WrittenTypes.DFunction _ | WrittenTypes.DValue _
      | WrittenTypes.DModule _ | WrittenTypes.DType _ | WrittenTypes.DImpl _
      | WrittenTypes.DExpr _ | WrittenTypes.DAssertion _ | WrittenTypes.DTest _
        ->
          [])
  |> Result.ok

(* Build stdlib in isolation, returning reusable result.
   This can be called once and the result reused for multiple user program compilations. *)
(* Without [testParts] the result leaves out what only the test runner reads
   (optimized bodies, typed AST, type map), so lowering does not hold them. *)
let buildSourceStdlibWithTrace ?(progress = fun _ -> ()) ?(testParts = true)
    loadSources target recorder =
  let measure ?stage name operation =
    Option.iter progress stage;
    let start = Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6 in
    let result = operation () in
    PipelineDiagnostics.recordPassTiming recorder name
      ((Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6) -. start);
    result
  in
  let* sources, darkInternals =
    measure ~stage:"parse" "Stdlib detail: Source loading and parsing" (fun () ->
        loadSources ())
  in
  let* _, checked, written =
    measure ~stage:"type-check" "Stdlib detail: Type checking" (fun () ->
        WrittenChecking.checkSourceUnitsWithBase None true false sources)
  in
  let env = WrittenChecking.typeCheckEnvironment checked in
  let symbols, tops = CheckedAST.viewProgram checked in
  let symbols, tops =
    CheckedMaterializeHelpers.materializeEqHelpersInTopLevelsWithIndexedSums
      symbols env.Types.aliasReg env.Types.indexedTypeReg
      env.Types.variantLookup env.Types.indexedSumTypeReg tops
  in
  let typed = CheckedAST.programFromCheckedParts (symbols, tops) in
  (* Extract generic function definitions for on-demand monomorphization. *)
  let generic = SpecializationIdentity.extractGenericFuncDefs typed in
  (* Build module registry once (reused across all compilations). *)
  let _moduleRegistry = DarkStdlib.buildModuleRegistry () in
  let* conversion =
    measure ~stage:"convert" "Stdlib detail: Declaration conversion" (fun () ->
        P.convertTypedDeclarationsWithTrace recorder None (P.Monomorphize None)
          env typed)
  in
  let start = Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6 in
  let elapsed () =
    (Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6) -. start
  in
  let registries = conversion.P.registries in
  let returns = P.extractReturnTypes registries.AST_to_ANF.funcReg in
  let names = X.buildBaseFuncNames registries in
  let context =
    X.buildContext target conversion.P.symbols env
      (X.checkedValueArtifacts typed)
      generic K.empty registries names returns
  in
  let context =
    {
      context with
      X.writtenEnvironment =
        Some
          (WrittenChecking.includeAllocatedFunctions conversion.P.symbols
             written
          |> WrittenChecking.declareDarkInternals darkInternals);
    }
  in
  let options = CompilerOptions.defaultOptions in
  progress "optimize";
  let* functions, ssa, typeMap =
    ANFPipeline.buildAnf 0 options elapsed registries
      (CheckedAST.nextFunctionOrdinal conversion.P.symbols)
      ANFPipeline.stdlibInliningConfig FunctionIdMap.empty M.empty F.empty
      conversion.P.functions FunctionIdMap.empty false recorder
  in
  let context = X.includeCompiledFunctions functions context in
  let anfMap =
    List.map (fun (func : ANF.functionDef) -> (func.ANF.name, func)) functions
    |> M.of_list
  in
  let ids, launch, launchInit = X.stdlibFunctionFacts anfMap in
  let anfMap = if testParts then anfMap else M.empty in
  let definitionNames =
    CheckedAST.programTopLevels typed
    |> List.filter_map (function
      | CheckedAST.FunctionDef fn -> Some fn.CheckedAST.name
      | CheckedAST.ValueDef value -> Some value.CheckedAST.name
      | CheckedAST.TypeDef _ | CheckedAST.Expression _ -> None)
  in
  let typed =
    if testParts then typed
    else CheckedAST.programFromCheckedParts (CheckedAST.emptySymbols (), [])
  in
  let inline =
    InliningCommon.buildExternalCandidateInfoMap InliningCommon.defaultConfig
      conversion.P.functions
  in
  let anfGraph = ANFDeadCodeElimination.buildCallGraph functions in
  progress "lower";
  let* allocated, summaries =
    NativePipeline.lowerToAllocatedLirWithKnown FunctionIdMap.empty target 0
      options elapsed recorder None None "stdlib" ssa typeMap registries None
      returns
  in
  let callGraph =
    DeadCodeElimination.buildCallGraph
      (List.map
         (fun (func : LIR.functionDef) -> (func.LIR.name, func.LIR.id))
         allocated
      |> M.of_list)
      allocated
  in
  Ok
    {
      X.typedAST = typed;
      context;
      allocatedFunctions = allocated;
      callGraphSummaries = summaries;
      stdlibCallGraph = callGraph;
      stdlibAnfFunctions = anfMap;
      stdlibFunctionIds = ids;
      stdlibDefinitionNames = definitionNames;
      stdlibLaunchState = launch;
      stdlibLaunchInitializer = launchInit;
      stdlibInlineCandidates = inline;
      stdlibAnfCallGraph = anfGraph;
      stdlibTypeMap = (if testParts then typeMap else ANF.TypeMap.empty);
    }

let buildStdlibFromSources ?recorder target sources =
  buildSourceStdlibWithTrace (fun () -> Ok (sources, S.empty)) target recorder

let buildStdlibWithTrace ?progress ?testParts ?decisions target recorder =
  buildSourceStdlibWithTrace ?progress ?testParts (fun () ->
      loadStdlib ?decisions false)
    target recorder

let buildImportedTestStdlibWithTrace ?testParts target recorder =
  buildSourceStdlibWithTrace ?testParts (fun () -> loadStdlib true) target
    recorder

let buildStdlib ?progress ?decisions target =
  buildStdlibWithTrace ?progress ?decisions target None

(* Build stdlib specializations for a spec set and merge them into the stdlib result. *)
let buildStdlibSpecializations (stdlib : X.stdlibResult) specs externalTypes
    externalVariants externalSymbols recorder =
  if Specs.is_empty specs then Ok stdlib
  else
    let base = stdlib.X.context in
    let env = base.X.typeCheckEnv in
    let variants = M.fold M.add externalVariants env.Types.variantLookup in
    let indexed =
      Types.indexTypeRegistry variants
        (TypeRegistries.recordTypeParamsRegistry externalTypes)
        (TypeRegistries.recordFieldsRegistry externalTypes)
    in
    let types = M.fold M.add indexed env.Types.indexedTypeReg in
    let symbols =
      CheckedAST.includeTypeMetadata externalSymbols base.X.symbols
    in
    let symbols =
      M.fold
        (fun name (info : Types.sumTypeInfo) symbols ->
          List.fold_left
            (fun symbols (variant : Types.sumVariantInfo) ->
              snd
                (CheckedAST.internConstructor name variant.Types.name
                   variant.Types.tag symbols))
            symbols info.Types.variants)
        (Types.indexSumTypeRegistry variants)
        symbols
    in
    let* specialization =
      Monomorphization.specializeFromSpecs symbols base.X.genericFuncDefs specs
    in
    let initialSpecs =
      P.mergeSpecRegistries base.X.specRegistry
        specialization.SpecializationIdentity.specRegistry
    in
    let existing =
      M.to_seq stdlib.X.stdlibFunctionIds |> Seq.map fst |> S.of_seq
    in
    let newFunctions =
      List.filter
        (fun (artifact : SpecializationIdentity.genericFunctionArtifact) ->
          not
            (S.mem artifact.SpecializationIdentity.func.CheckedAST.name existing))
        specialization.SpecializationIdentity.specializedFuncs
    in
    if newFunctions = [] then
      Ok { stdlib with X.context = { base with X.specRegistry = initialSpecs } }
    else
      let* typeDefs, _ = AST_to_ANF.splitDeclarations stdlib.X.typedAST in
      let symbols, functions =
        SpecializationIdentity.importSpecializedFunctions
          specialization.SpecializationIdentity.symbols newFunctions
      in
      let symbols, initialTops =
        List.fold_left
          (fun (symbols, all) func ->
            let symbols, tops =
              CheckedMaterializeHelpers.materializeEqHelpersInTopLevels symbols
                env.Types.aliasReg types variants
                [ CheckedAST.FunctionDef func ]
            in
            (symbols, tops :: all))
          (symbols, []) functions
      in
      let initialFunctions =
        List.rev initialTops |> List.concat
        |> List.filter_map (function
          | CheckedAST.FunctionDef func -> Some func
          | _ -> None)
      in
      let helperSpecs =
        List.map
          (Monomorphization.collectTypeAppsFromFunc symbols)
          initialFunctions
        |> List.fold_left Specs.union Specs.empty
        |> Specs.filter (fun (name, _) -> M.mem name base.X.genericFuncDefs)
      in
      let* helper =
        Monomorphization.specializeFromSpecs symbols base.X.genericFuncDefs
          helperSpecs
      in
      let combined =
        P.mergeSpecRegistries initialSpecs
          helper.SpecializationIdentity.specRegistry
      in
      let symbols, helpers =
        SpecializationIdentity.importSpecializedFunctions
          helper.SpecializationIdentity.symbols
          helper.SpecializationIdentity.specializedFuncs
      in
      let tops =
        helpers @ initialFunctions
        |> List.filter (fun (func : CheckedAST.functionDef) ->
            not (S.mem func.CheckedAST.name existing))
        |> List.map (fun func -> CheckedAST.FunctionDef func)
      in
      let symbols, tops =
        CheckedMaterializeHelpers.materializeEqHelpersInTopLevels symbols
          env.Types.aliasReg types variants tops
      in
      let _, materialized =
        List.fold_left
          (fun (seen, all) top ->
            match top with
            | CheckedAST.FunctionDef func
              when not (S.mem func.CheckedAST.name seen) ->
                (S.add func.CheckedAST.name seen, func :: all)
            | _ -> (seen, all))
          (S.empty, []) tops
      in
      let materialized = List.rev materialized in
      let symbols, checkedDefs =
        List.fold_left
          (fun (symbols, defs) typeDef ->
            let name =
              match typeDef with
              | AST.RecordDef (name, _, _)
              | AST.SumTypeDef (name, _, _)
              | AST.TypeAlias (name, _, _) ->
                  name
            in
            let id, symbols = CheckedAST.internType name symbols in
            ( symbols,
              CheckedAST.TypeDef (id, CheckedAST.checkedTypeDef typeDef) :: defs
            ))
          (symbols, []) typeDefs
      in
      let program =
        CheckedAST.programFromCheckedParts
          ( symbols,
            List.rev checkedDefs
            @ List.map (fun func -> CheckedAST.FunctionDef func) materialized )
      in
      let renderingEnv =
        {
          env with
          Types.indexedTypeReg = types;
          indexedSumTypeReg = Types.indexSumTypeRegistry variants;
          variantLookup = variants;
        }
      in
      let* program =
        P.prepareDiagnosticRenderers renderingEnv base.X.genericFuncDefs
          existing combined program
      in
      let* prepared =
        P.prepareProgramForAnf (P.ReplaceTypeApps combined)
          base.X.lambdaLiftTypeReg base.X.lambdaLiftVariantLookup
          base.X.baseFuncNames base.X.lambdaLiftFunctions base.X.checkedValues
          recorder program
      in
      let* typeDefs, functions = AST_to_ANF.splitDeclarations prepared in
      let symbols = CheckedAST.programSymbols prepared in
      let registries, local, functions =
        P.buildRegistriesForProgram recorder
          (CheckedAST.nextFunctionOrdinal base.X.symbols)
          symbols true base.X.registries.AST_to_ANF.moduleRegistry
          base.X.registries typeDefs functions
      in
      let registries =
        {
          registries with
          AST_to_ANF.functionIds =
            M.fold M.add
              (CheckedAST.functionIds symbols)
              registries.AST_to_ANF.functionIds;
          functionNames =
            FunctionIdMap.fold
              (fun values id name -> FunctionIdMap.add id name values)
              registries.AST_to_ANF.functionNames
              (CheckedAST.functionNames symbols);
          typeReg = M.fold M.add externalTypes registries.AST_to_ANF.typeReg;
          recordFieldsReg =
            M.fold M.add
              (TypeRegistries.recordFieldsRegistry externalTypes)
              registries.AST_to_ANF.recordFieldsReg;
          recordTypeParamsReg =
            M.fold M.add
              (TypeRegistries.recordTypeParamsRegistry externalTypes)
              registries.AST_to_ANF.recordTypeParamsReg;
          variantLookup =
            M.fold M.add externalVariants registries.AST_to_ANF.variantLookup;
          sumMetadata =
            LoweringPrimitives.mergeSumMetadata
              registries.AST_to_ANF.sumMetadata
              (LoweringPrimitives.sumMetadataFromVariantLookup externalVariants);
          rcSumShapeReg =
            M.fold M.add
              (TypeRegistries.rcSumShapeRegistryFromVariantLookup
                 externalVariants)
              registries.AST_to_ANF.rcSumShapeReg;
        }
      in
      let localReturns = P.extractReturnTypes local.AST_to_ANF.funcReg in
      let* anf, _ =
        AST_to_ANF.convertFunctions symbols registries (ANF.VarGen 0) functions
      in
      let options = CompilerOptions.defaultOptions in
      let start = Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6 in
      let elapsed () =
        (Int64.to_float (Mtime_clock.elapsed_ns ()) /. 1e6) -. start
      in
      let* optimized, ssa, typeMap =
        ANFPipeline.buildAnf 0 options elapsed registries
          (CheckedAST.nextFunctionOrdinal symbols)
          ANFPipeline.stdlibInliningConfig FunctionIdMap.empty M.empty F.empty
          anf FunctionIdMap.empty false recorder
      in
      let newMap =
        List.map
          (fun (func : ANF.functionDef) -> (func.ANF.name, func))
          optimized
        |> M.of_list
      in
      let returns = X.mergeReturnTypes base.X.returnTypes localReturns in
      let* allocated, summaries =
        NativePipeline.lowerToAllocatedLirWithKnown stdlib.X.callGraphSummaries
          base.X.target 0 options elapsed recorder None None
          "stdlib_specializations" ssa typeMap registries None returns
      in
      let allLir = stdlib.X.allocatedFunctions @ allocated in
      let typeMap = ANF.TypeMap.merge stdlib.X.stdlibTypeMap typeMap in
      let anfMap = M.fold M.add newMap stdlib.X.stdlibAnfFunctions in
      let newIds, newLaunch, newInitializer = X.stdlibFunctionFacts newMap in
      let newInline =
        InliningCommon.buildExternalCandidateInfoMap
          InliningCommon.defaultConfig anf
      in
      let inline =
        FunctionIdMap.fold
          (fun values id info -> FunctionIdMap.add id info values)
          stdlib.X.stdlibInlineCandidates newInline
      in
      let allAnf = M.bindings anfMap |> List.map snd in
      let callGraph =
        DeadCodeElimination.buildCallGraph
          (List.map
             (fun (func : LIR.functionDef) -> (func.LIR.name, func.LIR.id))
             allLir
          |> M.of_list)
          allLir
      in
      let anfGraph = ANFDeadCodeElimination.buildCallGraph allAnf in
      let names =
        List.fold_left
          (fun names (func : ANF.functionDef) -> S.add func.ANF.name names)
          base.X.baseFuncNames optimized
      in
      let lambdaTypes, lambdaVariants =
        LiftFunctions.prepareLambdaLiftBaseTypes registries.AST_to_ANF.typeReg
          registries.AST_to_ANF.variantLookup
      in
      let context =
        {
          base with
          X.symbols;
          writtenEnvironment =
            Option.map
              (WrittenChecking.includeAllocatedFunctions symbols)
              base.X.writtenEnvironment;
          specRegistry = combined;
          registries;
          baseFuncNames = names;
          lambdaLiftFunctions =
            X.buildLambdaLiftFunctionCatalog registries names returns;
          lambdaLiftTypeReg = lambdaTypes;
          lambdaLiftVariantLookup = lambdaVariants;
          returnTypes = returns;
        }
        |> X.includeCompiledFunctions optimized
      in
      Ok
        {
          stdlib with
          X.context;
          allocatedFunctions = allLir;
          callGraphSummaries =
            CompilationCacheIdentity.mergeFunctionSummaries
              stdlib.X.callGraphSummaries summaries;
          stdlibCallGraph = callGraph;
          stdlibAnfFunctions = anfMap;
          stdlibFunctionIds = M.fold M.add newIds stdlib.X.stdlibFunctionIds;
          stdlibLaunchState = F.union newLaunch stdlib.X.stdlibLaunchState;
          stdlibLaunchInitializer =
            (match newInitializer with
            | Some _ -> newInitializer
            | None -> stdlib.X.stdlibLaunchInitializer);
          stdlibInlineCandidates = inline;
          stdlibAnfCallGraph = anfGraph;
          stdlibTypeMap = typeMap;
        }
