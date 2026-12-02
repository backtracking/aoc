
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

let count = A.make 6 0
let add c = let c = position c in count.(c) <- count.(c) + 1
let () = String.iter add pgm

let best p =
  let moves = Array.init 6 (fun i ->
    if count.(i) = 0 then -1, i else
    let d = i - (p mod 6) in (if d <= 0 then d+6 else d), i) in
  A.sort Stdlib.compare moves;
  let d, i = moves.(5) in
  printf "best move %d, distance %d@." i d;
  count.(i) <- count.(i) - 1;
  d

let rec move p todo =
  if todo = 0 then p else
  move (p + best p) (todo - 1)

let distance = move 0 n
let () = printf "distance = %d@." distance

