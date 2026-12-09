
open Format
open Lib
open Grid

let g = read stdin
let h = height g and w = width g
let () = printf "size = %dx%d@." h w

let () =
 set g (0,   0  ) 'F';
 set g (0,   w-1) '7';
 set g (h-1, 0  ) 'L';
 set g (h-1, w-1) 'J'

let connect_west p =
  let p = west p in inside g p && let c = get g p in c = '-' || c = 'F' || c = 'L'
let connect_east p =
  let p = east p in inside g p && let c = get g p in c = '-' || c = 'J' || c = '7'
let connect_north p =
  let p = north p in inside g p && let c = get g p in c = '|' || c = 'F' || c = '7'
let connect_south p =
  let p = south p in inside g p && let c = get g p in c = '|' || c = 'J' || c = 'L'
let dont_connect_west p =
  let p = west p in not (inside g p) || let c = get g p in c = '|' || c = '#' || c = '7' || c = 'J'
let dont_connect_east p =
  let p = east p in not (inside g p) || let c = get g p in c = '|' || c = '#' || c = 'F' || c = 'L'
let dont_connect_north p =
  let p = north p in not (inside g p) || let c = get g p in c = '-' || c = '#' || c = 'J' || c = 'L'
let dont_connect_south p =
  let p = south p in not (inside g p) || let c = get g p in c = '-' || c = '#' || c = 'F' || c = '7'

let deduce () =
  let change = ref false in
  let set p c = set g p c; change := true in
  let guess (i,j as p) =
    if connect_west  p && (connect_east  p || dont_connect_north p && dont_connect_south p) then set p '-' else
    if dont_connect_north p && dont_connect_south p then set p '-' else
    if connect_north p && (connect_south p || dont_connect_west p && dont_connect_east p) then set p '|' else
    if dont_connect_west p && dont_connect_east p then set p '|' else
    if connect_west  p && connect_north p then set p 'J' else
    if connect_west  p && connect_south p then set p '7' else
    if connect_east  p && connect_south p then set p 'F' else
    if connect_east  p && connect_north p then set p 'L' else
    if dont_connect_west p && dont_connect_north p then set p 'F' else
    if dont_connect_west p && dont_connect_south p then set p 'L' else
    if dont_connect_east p && dont_connect_north p then set p '7' else
    if dont_connect_east p && dont_connect_south p then set p 'J' else
    ()
  in
  let guess p t = if t = '.' then guess p in
  iter guess g;
  !change

let () =
  while deduce () do () done;
  printf "%a@." print_chars g

let cost () =
  let tile = function
    | '|' -> 2
    | '-' -> 3
    | 'F' -> 5
    | '7' -> 7
    | 'L' -> 11
    | 'J' -> 13
    | '.' | '#' -> 0
    | _ -> assert false in
  let s = ref 0 in
  let add (i,j) t =
    s += tile t * (1 + i + 1000*j)
  in
  iter add g;
  !s

let () = printf "total cost = %d@." (cost ())

(* part 2 *)

let any p = inside g p && get g p = '.'
let any_west  p = any (west  p)
let any_east  p = any (east  p)
let any_north p = any (north p)
let any_south p = any (south p)

let close () =
  let rec walk todo f p =
    (* printf "walk %d from=%a p=%a@." todo print_position f print_position p; *)
    (* printf "%a@." print_chars g; *)
    (* (if todo = 9 then exit 0); *)
    if p = (0,0) then
      todo = 0
    else
    let move c q =
      (* assert (get g c = '.'); *)
      inside g q && ((set g p c; walk (todo-1) p q) || (set g p '.'; false)) in
    match get g p with
    | '.' when f = north p && connect_south p -> move '|' (south p)
    | '.' when f = north p && connect_west  p -> move 'J' (west  p)
    | '.' when f = north p && connect_east  p -> move 'L' (east  p)
    | '.' when f = north p -> any_south p && move '|' (south p)
                           || any_west  p && move 'J' (west  p)
                           || any_east  p && move 'L' (east  p)
    | '.' when f = south p && connect_north p -> move '|' (north p)
    | '.' when f = south p && connect_west  p -> move '7' (west  p)
    | '.' when f = south p && connect_east  p -> move 'F' (east  p)
    | '.' when f = south p -> any_north p && move '|' (north p)
                           || any_west  p && move '7' (west  p)
                           || any_east  p && move 'F' (east  p)
    | '.' when f = west p && connect_east  p -> move '-' (east  p)
    | '.' when f = west p && connect_south p -> move '7' (south p)
    | '.' when f = west p && connect_north p -> move 'J' (north p)
    | '.' when f = west p -> any_east  p && move '-' (east  p)
                          || any_south p && move '7' (south p)
                          || any_north p && move 'J' (north p)
    | '.' when f = east p && connect_west  p -> move '-' (west  p)
    | '.' when f = east p && connect_north p -> move 'L' (north p)
    | '.' when f = east p && connect_south p -> move 'F' (south p)
    | '.' when f = east p -> any_west  p && move '-' (west  p)
                          || any_north p && move 'L' (north p)
                          || any_south p && move 'F' (south p)
    | '.' -> assert false
    | 'F' -> if f = east p then walk todo p (south p) else walk todo p (east p)
    | 'J' -> if f = west p then walk todo p (north p) else walk todo p (west p)
    | 'L' -> if f = east p then walk todo p (north p) else walk todo p (east p)
    | '7' -> if f = west p then walk todo p (south p) else walk todo p (west p)
    | '-' -> if f = west p then walk todo p (east  p) else walk todo p (west p)
    | '|' -> if f = south p then walk todo p (north p) else walk todo p (south p)
    | _ -> assert false
  in
  let todo = fold (fun _ c todo -> if c = '.' then todo+1 else todo) g 0 in
  walk todo (0,0) (0,1)

let () =
  close ();
  printf "%a@." print_chars g;
  printf "total cost = %d@." (cost ())
