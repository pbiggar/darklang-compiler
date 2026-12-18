(* busy_executable_regression.ml - A program written and run while other threads start processes is never busy. *)
open Dark_compiler
module O = CompilerOptions

let require = function Ok result -> result | Error message -> failwith message

let () =
  let target = require (Platform.detectHostTarget ()) in
  let program = In_channel.with_open_bin "/bin/true" In_channel.input_all in
  let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
  let running = Atomic.make true in
  (* Other threads starting processes while this one writes the program it runs next. *)
  let spawner () =
    while Atomic.get running do
      match
        SourcePreparation.tryStartProcess
          {
            SourcePreparation.fileName = "/bin/true";
            arguments = [];
            environment = [];
            stdin = devnull;
            stdout = devnull;
            stderr = devnull;
          }
      with
      | Ok pid -> ignore (Unix.waitpid [] pid)
      | Error message -> failwith message
    done
  in
  let spawners = List.init 16 (fun _ -> Thread.create spawner ()) in
  let failures =
    List.init 1000 (fun _ ->
        CompilerExecution.executeCaptured target 0 O.Closed
          (Bytes.of_string program))
    |> List.filter (fun output -> output.O.exitCode <> 0)
  in
  Atomic.set running false;
  List.iter Thread.join spawners;
  match failures with
  | [] -> print_endline "A program written beside concurrent process starts runs"
  | first :: _ ->
      failwith
        (Printf.sprintf "%d of 1000 runs failed to start: %s"
           (List.length failures) first.O.stderr)
