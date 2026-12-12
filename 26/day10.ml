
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

let good c = c <> '#'

let solve_one g =
  let module B = BFS(struct
    type t = position
    let hash = Hashtbl.hash
    let equal = (=)
    let success p = get g p = 'S'
    type move = unit
    let moves p =
      fold4 (fun q c acc -> if c <> '#' then ((),q) :: acc else acc) g p []
  end) in
  let startl = ref [] in
  let lookup p c = if c = '@' then startl := p :: !startl in
  iter lookup g;
  let sum = ref 0 in
  let solve start =
    let q, l = B.search start in
    assert (get g q = 'S');
    let len = List.length l in
    printf "len = %d@." len;
    len
  in
  List.iter (fun p -> sum := solve p + !sum) !startl;
  !sum


let () =
  let ans = ref 1 in
  List.iter (fun g -> ans := !ans * solve_one g) grids;
  printf "product = %d@." !ans



