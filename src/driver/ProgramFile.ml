(* ProgramFile.ml - Write a program to run, and start processes, so the program is never busy.

   A process started by another thread holds a copy of every open descriptor until it execs,
   close-on-exec ones included, and keeps the others for its whole life. If one of those is a
   writer to a program this process is about to run, the kernel refuses that run with ETXTBSY
   ("Text file busy"). Creating and writing a program and starting a process take one lock, and
   a start returns only once its child has exec'd, so no child can hold a writer to a program.
   `Filename.temp_file` opens its file for writing without close-on-exec, so it is inside the
   lock too. *)

let lock = Mutex.create ()

let exclusively f =
  Mutex.lock lock;
  Fun.protect ~finally:(fun () -> Mutex.unlock lock) f

let starting start = exclusively start

let create prefix suffix bytes =
  exclusively (fun () ->
      let path = Filename.temp_file prefix suffix in
      let fd =
        Unix.openfile path [ Unix.O_WRONLY; Unix.O_CLOEXEC; Unix.O_TRUNC ] 0
      in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          let rec from offset =
            if offset < Bytes.length bytes then
              from
                (offset
                + Unix.write fd bytes offset (Bytes.length bytes - offset))
          in
          from 0);
      Unix.chmod path 0o700;
      path)
