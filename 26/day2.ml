
open Format
open Lib

let pgm = input_line stdin
let n = String.length pgm
let () = printf "program length = %d@." n

let position = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _   -> assert false

let rec move p i =
  if i = n then p else
  let d = position pgm.[i] - (p mod 6) in
  let p = if d <= 0 then p + d + 6 else p + d in
  move p (i + 1)

let distance = move 0 0
let () = printf "distance = %d@." distance

