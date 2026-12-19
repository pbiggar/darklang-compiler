(* Run the native compiler command line. *)
let () =
  (* A compile is short and allocates a lot: trade some memory for less
     collection work. *)
  Gc.set
    { (Gc.get ()) with Gc.space_overhead = 200; minor_heap_size = 8_388_608 };
  exit
    (Dark_compiler.Program.main
       (Array.sub Sys.argv 1 (Array.length Sys.argv - 1)))
