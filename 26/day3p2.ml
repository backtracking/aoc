
open Format
open Lib
open Grid

let forest = read stdin
let h = height forest and w = width forest
let () = printf "size = %dx%d@." h w

let count = ref 0
let add (i,j) c =
  (* printf "i,j=%d,%d@." i j; *)
  if c = '#' then
  for x = 1 to w-j-1 do for y = 0 to j do
    (* printf "  x=%d,y=%d@." x y; *)
    let p1 = (i + y    , j + x    ) in
    let p2 = (i + y + x, j + x - y) in
    let p3 = (i + x    , j - y    ) in
    if inside forest p1 && get forest p1 = '#'
    && inside forest p2 && get forest p2 = '#'
    && inside forest p3 && get forest p3 = '#' then incr count
  done done

let () =
  iter add forest;
  printf "%d squares@." !count
