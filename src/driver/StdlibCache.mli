(* StdlibCache.mli - Reuse a prepared standard library across compiler processes. *)

(* How far a preparation is: waiting for process [pid] that is preparing the
   same cache, at a stage of a cold build, or done. *)
type progress =
  | Waiting of { pid : int; percent : int }
  | Stage of { stage : string; percent : int }
  | Ready of { cached : bool }

(* A reporter that prints each event as one JSON line on stderr
   (docs/compiler/progress.md). *)
val printJson : unit -> progress -> unit

(* The prepared stdlib for [target], read from [directory] when this exact
   executable stored it there before, otherwise built and stored. A cache that
   cannot be read or written only costs the rebuild; with no directory nothing
   is cached. One process at a time prepares into a directory; the others wait
   for its result. [withTests] adds upstream's test sources, as the test
   runner's imported tests need; [testParts] keeps what only the test
   runner reads (optimized bodies, typed AST, type map) in a cached result; [recorder] gets the
   pass timings of a build. *)
val buildStdlib :
  directory:string option ->
  ?progress:(progress -> unit) ->
  ?withTests:bool ->
  ?testParts:bool ->
  ?recorder:CompilerOptions.passTimingRecorder ->
  Platform.target ->
  (CompilationContexts.stdlibResult, string) result

(* Which imported declarations this executable compiles: read from
   [directory] when worked out there before, otherwise worked out and kept. *)
val selection :
  directory:string option -> (UpstreamSelection.decisions, string) result
