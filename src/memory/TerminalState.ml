(* TerminalState.ml - What a program puts back on its terminal when it ends,
   kept in the stdin state block. Stdlib.Cli.__Stdin.__ioTerminalMode writes
   it; each backend's terminal restore reads it before an exit or a runtime
   error message, and on SIGINT or SIGTERM. *)

let offset = 512
let savedFlag = 88
let savedMode = 0
let modeDescriptor = 128
let exitDescriptor = 136
let exitLength = 144
let exitBytes = 512
let exitCapacity = 512
let size = 1024
