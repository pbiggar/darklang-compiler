(* UpstreamSelection.mli - Which imported declarations darkc compiles, worked out by darkc itself. *)

(* Each imported declaration's disposition, by source file and item name. *)
type decisions

(* darkc's own declarations (the supplements) replace imported ones of the same
   kind and name; of copies in several files the first is kept; the rest are
   kept until [check] fails on them, and those that fail are left out, along
   with whatever then fails for lack of them. *)
val compute :
  check:
    (?only:(string -> bool) ->
    Validation.validatedSourceFile list ->
    (unit, string) result) ->
  roots:string list ->
  supplements:string list ->
  (string * SourceInventory.source) list ->
  (decisions, string) result

val annotate :
  decisions ->
  string * SourceInventory.source ->
  string * SourceInventory.source

val toText : decisions -> string
val ofText : string -> decisions option

(* The declarations left out: file, item, reason, diagnostic. *)
val blocked : decisions -> (string * string * string * string) list
