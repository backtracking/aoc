
open Format
open Lib
open Grid

let forest = read stdin
let h = height forest and w = width forest
let () = printf "size = %dx%d@." h w

let count = ref 0
let add (i,j) c =
  if c = '#' then
  for size = 1 to min (w-j-1) (h-i-1) do
    if get forest (i,j+size) = '#'
    && get forest (i+size,j) = '#'
    && get forest (i+size,j+size) = '#' then incr count
  done

let () =
  iter add forest;
  printf "%d squares@." !count
