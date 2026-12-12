(* ProcessStack.ml - Sizes of the stack that an executable's _start maps for itself. *)

(* Address space only: pages cost memory once recursion touches them. *)
let reserveBytes = 0x1_0000_0000L
let minimumBytes = 0x100_0000L
let guardBytes = 0x10_0000
let signalStackBytes = 0x1_0000

let overflowMessage =
  "Uncaught exception: Too many calls waiting to return: a function probably calls \
   itself with no way out. A call that is the last thing its function does doesn't \
   count\n"
