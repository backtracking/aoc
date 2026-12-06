
open Format
open Lib
open Grid

let connections: (int, int list) H.t = H.create 1024

let add i j =
  H.replace connections i (j :: try H.find connections i with Not_found -> [])

let add i j =
  (* printf "add %d %d@." i j; *)
  add i j; add j i

let get = H.find connections

let () =
  let handle s =
    Scanf.sscanf s "%d-%s" (fun i r ->
      (* printf "%S => i=%d s=%s@." s i r; *)
      split_ints ~sep:',' r |> List.iter (add i))
  in
  iter_lines stdin handle

let shortest_path i j =
  let pred: (int, int) H.t = H.create 16 in
  let visited: (int, unit) H.t = H.create 16 in
  let rec path p k =
    if k = i then i :: p else
    let k' = H.find pred k in path (k :: p) k' in
  let rec bfs current next = match current with
    | s :: _ when s = j -> raise Exit
    | s :: current ->
        let next = List.fold_left (fun next k ->
          if not (H.mem visited k) then (H.add visited k ();
                                         H.add pred k s; k :: next) else next)
          next (get s) in
        bfs current next
    | [] -> bfs next []
  in
  try bfs [i] [] with Exit -> path [] j

let print_path p =
  List.iter (fun k -> printf "-%d-" k) p; printf "@."

let print_grid = Grid.print (fun fmt _p v -> fprintf fmt "[%d]" v)

module S = Set.Make(Int)

let () =
  let n = H.length connections in
  printf "%d lights@." n;
  let s = truncate (sqrt (float n)) in
  assert (n = s * s);
  printf "size = %d@." s;
  let g = Grid.make s s (-1) in
  (* 1. find corners *)
  let corners =
    H.fold (fun i l acc -> if List.length l = 2 then i::acc else acc) connections [] in
  match corners with
  | [c0;c1;c2;c3] ->
      printf "corners: %d %d %d %d@." c0 c1 c2 c3;
      let p01 = shortest_path c0 c1 in
      let p02 = shortest_path c0 c2 in
      let last,p = if List.length p01 = s then c1, p01
                   else (assert (List.length p02 = s); c2, p02) in
      (* printf "first line: "; print_path p; *)
      let used = H.create 16 in
      let set p v =
        assert (not (H.mem used v));
        H.add used v p;
        assert (Grid.get g p = -1);
        Grid.set g p v
      in
      let adj p =
        let v = Grid.get g p in
        List.fold_left (fun s x -> if H.mem used x then s else S.add x s) S.empty (get v) in
      (* first line *)
      let j = ref 0 in List.iter (fun k -> set (0, !j) k; incr j) p;
      (* fill next lines *)
      for i = 1 to s - 1 do
        for j = 0 to s - 1 do
          let up = adj (i-1, j) in
          let s = if j = 0 then up else S.inter up (adj (i, j-1)) in
          assert (S.cardinal s = 1);
          let v = S.choose s in
          set (i,j) v;
        done
      done;
      printf "%a@." print_grid g;
      printf "center light = %d@." (Grid.get g (s/2, s/2));
      (* part 2 done manually *)
      printf "ID 1 at %a@." Grid.print_position (H.find used 1);
      printf "ID 2 at %a@." Grid.print_position (H.find used 2);
      printf "ID 3 at %a@." Grid.print_position (H.find used 3);
      printf "ID 2026 at %a@." Grid.print_position (H.find used 2026);
      printf "left rotate@.";
      let g = Grid.rotate_left g in
      Grid.iter (fun p v ->
          if v = 1 || v = 2 || v = 3 || v = 2026 then
            printf "ID %d at (%a)@." v print_position p) g;
      ()
  | _ -> assert false

