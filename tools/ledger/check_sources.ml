(* check_sources.ml - Work out which imported declarations darkc compiles, list them in
   TestResults/porting/declarations.tsv, and check the selected library (natively with --native). *)
[@@@warning "-4"]

open Dark_compiler
module X = CompilationContexts

let ( let* ) = Result.bind
let read path = In_channel.with_open_bin path In_channel.input_all

let lines path =
  String.split_on_char '\n' (read path)
  |> List.filter (fun line ->
      line <> "" && not (String.starts_with ~prefix:"#" line))

let check native root =
  let* reasons =
    CompilerAnnotations.readReasons
      (Filename.concat root "porting/compiler-reasons.json")
  in
  let* sidecar =
    CompilerAnnotations.readSidecar
      (Filename.concat root "porting/upstream-annotations.tsv")
  in
  let roots =
    lines (Filename.concat root "porting/upstream-sources.list")
    |> List.filter (String.starts_with ~prefix:"packages/")
    |> List.map (( ^ ) "upstream/")
  in
  let supplements = lines (Filename.concat root "library-sources.list") in
  let* sources =
    ResultList.traverse
      (fun file ->
        let* source =
          SourceInventory.parse
            ~annotations:(CompilerAnnotations.forSource sidecar file)
            ~reasons (read (Filename.concat root file))
        in
        Ok (file, source))
      (roots @ supplements)
  in
  let* decisions =
    UpstreamSelection.compute
      ~check:(fun ?only units ->
        Result.map ignore
          (WrittenChecking.checkSourceUnitsWithBase ?only None true false units))
      ~roots ~supplements sources
  in
  let sources = List.map (UpstreamSelection.annotate decisions) sources in
  (* Every imported declaration, whether it compiles, and if not why. *)
  let rows =
    List.concat_map
      (fun file ->
        SourceSelection.nodes file (List.assoc file sources)
        |> List.filter_map (fun (node : SourceSelection.node) ->
            match (node.SourceSelection.declaration, node.SourceSelection.disposition) with
            | (WrittenTypes.DTest _ | WrittenTypes.DAssertion _ | WrittenTypes.DModule _
              | WrittenTypes.DExpr _), _ ->
                None
            | _, CompilerAnnotations.Blocked { reason; diagnostic } ->
                Some (file, node.SourceSelection.name, reason, Option.value diagnostic ~default:"")
            | _, CompilerAnnotations.Replace _ -> Some (file, node.SourceSelection.name, "replaced", "")
            | _, _ -> Some (file, node.SourceSelection.name, "compiles", "")))
      roots
  in
  List.iter
    (fun directory ->
      try Unix.mkdir (Filename.concat root directory) 0o755
      with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
    [ "TestResults"; "TestResults/porting" ];
  Out_channel.with_open_bin (Filename.concat root "TestResults/porting/declarations.tsv")
    (fun channel ->
      List.iter
        (fun (file, item, status, diagnostic) ->
          let file = String.sub file 9 (String.length file - 9) in
          Printf.fprintf channel "%s\t%s\t%s\t%s\n" file item status diagnostic)
        (List.sort compare rows));
  Printf.printf "%d of %d imported declarations compile; TestResults/porting/declarations.tsv lists them\n"
    (List.length (List.filter (fun (_, _, status, _) -> status = "compiles" || status = "replaced") rows))
    (List.length rows);
  let validate roots label =
    let* selected =
      SourceSelection.select ~context:SourceContracts.emptyContext ~roots
        ~supplements ~sources
    in
    let units = List.map snd selected.SourceSelection.units in
    if native then (
      let* target = Platform.detectHostTarget () in
      Printf.eprintf "Native validation: %s\n%!" label;
      let recorder (timing : CompilerOptions.passTiming) =
        Printf.eprintf "%s: %.0fms\n%!" timing.CompilerOptions.pass
          (Int64.to_float timing.CompilerOptions.elapsed /. 1e6)
      in
      let* stdlib =
        StdlibCompilation.buildStdlibFromSources ~recorder target units
      in
      let request : X.compileRequest =
        {
          X.context = X.StdlibOnly stdlib;
          mode = CompilerOptions.TestExpression;
          sources =
            NonEmptyList.singleton
              {
                X.name = "native-source-reuse";
                purpose = NameSyntax.SourceUnitPurpose.Executable;
                source = "0L";
              };
          allowInternal = true;
          verbosity = 0;
          options = CompilerOptions.defaultOptions;
          packageValues = X.emptyPackageValueCatalog;
          packageManager = None;
          passTimingRecorder = None;
          session = None;
        }
      in
      let report = CompilerLibrary.compile request in
      Result.map (fun _ -> ()) report.CompilerOptions.result)
    else
      Result.map
        (fun _ -> ())
        (WrittenChecking.checkSourceUnitsWithBase None true false units)
  in
  let* () =
    if native then
      validate
        (List.filter (fun path -> not (Text.contains path "/tests/")) roots)
        "application library"
    else Ok ()
  in
  validate roots "test-helper library"

let () =
  match Array.to_list Sys.argv with
  | ([ _; root ] | [ _; "--native"; root ]) as arguments -> (
      match check (List.length arguments = 3) root with
      | Ok () ->
          print_endline
            "Selected source bodies and replacement contracts checked"
      | Error message ->
          prerr_endline message;
          exit 1)
  | _ ->
      prerr_endline "Usage: check_sources [--native] ROOT";
      exit 1
