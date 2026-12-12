
open Format
open Lib
open Grid

let grids =
  let grids: char Grid.t list ref = ref [] in
  let lines = Dynarray.create () in
  let make_grid () =
    let a = Dynarray.to_array lines in
    Dynarray.clear lines;
    let h = Array.length a and w = String.length a.(0) in
    printf "make grid %dx%d@." h w;
    let g = Grid.init h w (fun (i, j) -> a.(i).[j]) in
    grids := g :: !grids
  in
  let parse s = if s = "" then make_grid () else Dynarray.add_last lines s in
  iter_lines stdin parse;
  List.rev !grids

let manhattan (i,j) (i',j') = abs (i - i') + abs (j - j')

let solve_one g =
  printf "%a@." print_chars g;
  let startl = ref [] in
  let lookup p c = if c = '@' then startl := p :: !startl in
  iter lookup g;
  let target (i,j as p) = (* lookup down then right for the target *)
    let exception Found of position in
    try for j' = j to width g - 1 do
        for i' = i to height g - 1 do
        if get g (i', j') = 'S' then raise (Found (i',j'))
        done done; assert false
    with Found q ->
      printf "start=%a, target=%a@." print_position p print_position q; q in
  let targetl = List.map target !startl in
  let module B = Astar(struct
    type t = position list
    let hash = Hashtbl.hash
    let equal = (=)
    let success pl = List.for_all (fun p -> get g p = 'S') pl
    module Cost = Int
    type move = unit
    let heuristic pl =
      List.fold_left2 (fun h p t -> max h (manhattan p t)) 0 pl targetl
    let moves pl =
      let move acc dir =
        let move p = let q = dir p in if get g q <> '#' then q else p in
        let ql = List.map move pl in
        if ql <> pl then ((), 1, ql) :: acc else acc in
      List.fold_left move [] [north;south;west;east]
  end) in
  let _, l, _ = B.search !startl in
  let len = List.length l in
  printf "len = %d@." len;
  len

let () =
  let ans = ref 1 in
  List.iter (fun g -> ans := !ans * solve_one g) grids;
  printf "product = %d@." !ans
