(* StdlibCache.ml - Reuse a prepared standard library across compiler processes. *)

(* The prepared stdlib is plain data, so it survives Marshal. Its key is the
   digest of the running executable: the compiler code and the embedded
   stdlib sources are both inside it, so any rebuild misses the cache, and a
   value is only ever read back by the exact code that wrote it. *)

let targetName = function
  | Platform.LinuxX86_64 -> "linux-x86_64"
  | Platform.ARM64Backend Platform.LinuxARM64 -> "linux-arm64"
  | Platform.ARM64Backend Platform.MacOSARM64 -> "macos-arm64"

(* Hashing the executable costs more than the rest of a small compile, so
   the digest is kept next to the cache under the executable's identity
   (inode, size, modification time); any rebuild changes that. *)
let executableDigest directory =
  try
    let stat = Unix.stat Sys.executable_name in
    let identity =
      Printf.sprintf "%d %d %d %.9f" stat.Unix.st_dev stat.Unix.st_ino
        stat.Unix.st_size stat.Unix.st_mtime
    in
    let memo = Filename.concat directory "executable.digest" in
    let remembered =
      try
        match
          In_channel.with_open_bin memo In_channel.input_all
          |> String.split_on_char '\n'
        with
        | [ known; digest; "" ]
          when known = identity && String.length digest = 32 ->
            Some digest
        | _ -> None
      with Sys_error _ -> None
    in
    match remembered with
    | Some digest -> Some digest
    | None ->
        let digest = Digest.to_hex (Digest.file Sys.executable_name) in
        (try
           let temporary, channel =
             Filename.open_temp_file ~mode:[ Open_binary ] ~temp_dir:directory
               "digest-" ".partial"
           in
           output_string channel (identity ^ "\n" ^ digest ^ "\n");
           close_out channel;
           Sys.rename temporary memo
         with Sys_error _ -> ());
        Some digest
  with Sys_error _ | Unix.Unix_error _ -> None

(* The library with upstream's tests, and one keeping the test runner's
   parts, get their own names, so no one's cleanup removes another. *)
let cachePrefix withTests testParts target =
  "stdlib"
  ^ (if withTests then "+tests" else "")
  ^ (if testParts then "+full" else "")
  ^ "-" ^ targetName target ^ "-"

(* What UpstreamSelection worked out for this executable, kept beside its
   stdlib so a warm process doesn't work it out again. *)
let selection ~directory =
  let compute () = StdlibCompilation.selection () in
  match directory with
  | None -> compute ()
  | Some directory -> (
      match executableDigest directory with
      | None -> compute ()
      | Some digest -> (
          let path = Filename.concat directory ("selection-" ^ digest ^ ".tsv") in
          match
            try
              In_channel.with_open_bin path In_channel.input_all
              |> UpstreamSelection.ofText
            with Sys_error _ -> None
          with
          | Some decisions -> Ok decisions
          | None ->
              let computed = compute () in
              Result.iter
                (fun decisions ->
                  try
                    let temporary, channel =
                      Filename.open_temp_file ~mode:[ Open_binary ]
                        ~temp_dir:directory "selection-" ".partial"
                    in
                    output_string channel (UpstreamSelection.toText decisions);
                    close_out channel;
                    Sys.rename temporary path
                  with Sys_error _ -> ())
                computed;
              computed))

let read path : CompilationContexts.stdlibResult option =
  try
    In_channel.with_open_bin path (fun channel ->
        Some (Marshal.from_channel channel))
  with Sys_error _ | End_of_file | Failure _ -> None

let rec createDirectory path =
  if path <> "" && path <> "/" && not (Sys.file_exists path) then (
    createDirectory (Filename.dirname path);
    try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())

(* Write to a private temporary file, then rename, so a concurrent reader
   sees either nothing or a complete value. A failed write only loses the
   cache. *)
(* A compile never reads the optimized bodies, the typed AST or the type map;
   only the test runner does. Fewer objects also keep Marshal's position
   table, which doubles in size past a power of two, off the peak. *)
let write path prefix testParts (stdlib : CompilationContexts.stdlibResult) =
  let stdlib =
    if testParts then stdlib
    else
      {
        stdlib with
        CompilationContexts.stdlibAnfFunctions = StringOrder.Map.empty;
        typedAST = CheckedAST.programFromCheckedParts (CheckedAST.emptySymbols (), []);
        stdlibTypeMap = ANF.TypeMap.empty;
      }
  in
  let directory = Filename.dirname path in
  try
    let temporary, channel =
      Filename.open_temp_file ~mode:[ Open_binary ] ~temp_dir:directory
        "stdlib-" ".partial"
    in
    Fun.protect
      ~finally:(fun () ->
        close_out_noerr channel;
        if Sys.file_exists temporary then Sys.remove temporary)
      (fun () ->
        (* The passes leave a lot of garbage, and Marshal's tables would
           otherwise come on top of it. *)
        Gc.compact ();
        Marshal.to_channel channel stdlib [];
        close_out channel;
        Sys.rename temporary path;
        (* A stdlib written by an earlier build is never read again. *)
        let current = Filename.basename path in
        Array.iter
          (fun name ->
            if
              name <> current
              && String.starts_with ~prefix name
              && Filename.check_suffix name ".bin"
            then try Sys.remove (Filename.concat directory name) with Sys_error _ -> ())
          (Sys.readdir directory))
  with Sys_error _ | Unix.Unix_error _ -> ()

(* Only the lock holder writes, so any partial file left while holding it
   belongs to a writer that was killed. *)
let removePartials directory =
  try
    Array.iter
      (fun name ->
        if String.starts_with ~prefix:"stdlib-" name && Filename.check_suffix name ".partial"
        then try Sys.remove (Filename.concat directory name) with Sys_error _ -> ())
      (Sys.readdir directory)
  with Sys_error _ -> ()

type progress =
  | Waiting of { pid : int; percent : int }
  | Stage of { stage : string; percent : int }
  | Ready of { cached : bool }

(* Where each stage starts, in percent of a cold preparation's time. *)
let stagePercent = function
  | "parse" -> 0
  | "type-check" -> 10
  | "convert" -> 11
  | "optimize" -> 39
  | "lower" -> 83
  | "write" -> 95
  | _ -> 0

let jsonLine started event =
  let fields =
    match event with
    | Waiting { pid; percent } ->
        [ ("stage", `String "waiting"); ("percent", `Int percent); ("pid", `Int pid) ]
    | Stage { stage; percent } -> [ ("stage", `String stage); ("percent", `Int percent) ]
    | Ready { cached } ->
        [ ("stage", `String "ready"); ("percent", `Int 100); ("cached", `Bool cached) ]
  in
  Yojson.Safe.to_string
    (`Assoc
       ((("type", `String "progress") :: ("task", `String "prepare-stdlib") :: fields)
       @ [ ("elapsedMs", `Int (int_of_float ((Unix.gettimeofday () -. started) *. 1000.))) ]))

let printJson () =
  let started = Unix.gettimeofday () in
  fun event -> prerr_endline (jsonLine started event)

(* The lock file holds "<pid> <percent>" of the process preparing, so a
   waiting one can show how far it is. *)
let announce lock percent =
  try
    ignore (Unix.lseek lock 0 Unix.SEEK_SET);
    Unix.ftruncate lock 0;
    let line = Printf.sprintf "%d %d\n" (Unix.getpid ()) percent in
    ignore (Unix.write_substring lock line 0 (String.length line))
  with Unix.Unix_error _ -> ()

let holder lock =
  try
    ignore (Unix.lseek lock 0 Unix.SEEK_SET);
    let buffer = Bytes.create 64 in
    let count = Unix.read lock buffer 0 64 in
    ignore (Unix.lseek lock 0 Unix.SEEK_SET);
    Scanf.sscanf (Bytes.sub_string buffer 0 count) "%d %d" (fun pid percent ->
        Some (Waiting { pid; percent }))
  with Unix.Unix_error _ | Scanf.Scan_failure _ | Failure _ | End_of_file -> None

(* lockf locks from the current offset, which [holder] leaves at 0. *)
let rec acquire lock report last =
  match Unix.lockf lock Unix.F_TLOCK 0 with
  | () -> true
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EACCES), _, _) ->
      let current = holder lock in
      (match current with
      | Some event when current <> last -> report event
      | _ -> ());
      Unix.sleepf 0.5;
      acquire lock report current
  | exception Unix.Unix_error _ -> false

(* One preparation at a time per cache directory: a second process waits for
   the first one's result rather than building its own copy, which would
   double the memory. The kernel drops the lock when its holder exits, however
   it exits. *)
let withLock directory report operation =
  match
    createDirectory directory;
    Unix.openfile (Filename.concat directory "stdlib.lock")
      [ Unix.O_RDWR; Unix.O_CREAT; Unix.O_CLOEXEC ] 0o644
  with
  | exception (Sys_error _ | Unix.Unix_error _) -> None
  | lock ->
      Fun.protect
        ~finally:(fun () -> Unix.close lock)
        (fun () -> if acquire lock report None then Some (operation lock) else None)

(* With no directory nothing is cached: the stdlib is prepared in memory. *)
let buildStdlib ~directory ?(progress = fun _ -> ()) ?(withTests = false)
    ?(testParts = false)
    ?recorder target =
  let prefix = cachePrefix withTests testParts target in
  let cached stdlib =
    progress (Ready { cached = true });
    Ok stdlib
  in
  let build ?lock ?path () =
    let stage name =
      let percent = stagePercent name in
      Option.iter (fun lock -> announce lock percent) lock;
      progress (Stage { stage = name; percent })
    in
    let built =
      if withTests then
        StdlibCompilation.buildImportedTestStdlibWithTrace ~testParts target
          recorder
      else
        Result.bind (selection ~directory) (fun decisions ->
            StdlibCompilation.buildStdlibWithTrace ~progress:stage ~testParts
              ~decisions target recorder)
    in
    (match built with
    | Ok stdlib ->
        Option.iter
          (fun path ->
            stage "write";
            write path prefix testParts stdlib)
          path
    | Error _ -> ());
    if Result.is_ok built then progress (Ready { cached = false });
    built
  in
  match directory with
  | None -> build ()
  | Some directory -> (
      (try createDirectory directory
       with Unix.Unix_error _ | Sys_error _ -> ());
      match executableDigest directory with
      | None -> build ()
      | Some digest -> (
          let path = Filename.concat directory (prefix ^ digest ^ ".bin") in
          let underLock lock =
            match read path with
            | Some stdlib -> cached stdlib
            | None ->
                removePartials directory;
                build ~lock ~path ()
          in
          match read path with
          | Some stdlib -> cached stdlib
          | None -> (
              match withLock directory progress underLock with
              | Some built -> built
              | None -> build ())))
