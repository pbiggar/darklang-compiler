(* Where a program keeps what it puts back on its terminal when it ends. *)

val offset : int
(** The block's offset in the stdin state. The offsets below are from it, but
    [savedFlag], which is the stdin state's own. *)

val savedFlag : int
(** Nonzero while [savedMode] is to be put back: raw mode is on. *)

val savedMode : int
(** The terminal's mode before its first switch to raw, as TCGETS read it. *)

val modeDescriptor : int
(** The descriptor [savedMode] was read from. *)

val exitDescriptor : int
(** Where the exit bytes go. *)

val exitLength : int
(** How many exit bytes there are; zero for none. *)

val exitBytes : int
(** The exit bytes. *)

val exitCapacity : int
(** The most exit bytes a program can give. *)

val size : int
(** The block's size. *)
