(* ProgramFile.mli - Write a program to run, and start processes, so the program is never busy. *)

(* A new temporary file named <param prefix>…<param suffix> holding <param bytes>, executable by
   its owner. No process starts while it is open for writing. *)
val create : string -> string -> bytes -> string

(* Run a process start: one at a time, and never while a program is being written. *)
val starting : (unit -> 'a) -> 'a
