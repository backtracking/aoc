
open Format
open Lib

type id = string
type point = int * int
type instr =
  | At of point
  | From of point * id
  | Between of id * id

let memo: (id, point) H.t = H.create 1024

let where: (id, instr) H.t = H.create 1024
let add x i = H.add where x i

let parse_line s =
  (* printf "s=%S@." s; *)
  let point s = match split_strings ~sep:',' s with
    | [x;y] -> int_of_string x, int_of_string y
    | _ -> assert false in
  match split_strings s with
  | [x; "is"; "at"; p] -> add x (At (point p))
  | [x; "is"; "between"; y; "and"; z] -> add x (Between (y, z))
  | [x; "is"; d; "from"; y] ->
      let i,j as d = point d in
      add x (From (d, y));
      (* add y (From ((-i,-j), x)) *)
  | _ -> assert false

let () = iter_lines stdin parse_line

let opp (di, dj) = (-di, -dj)

(* get rid of equalities *)
module UF = MakeUF(String)
let repr: string -> string =
  let uf = H.create 1024 in
  let declare x = H.replace uf x (UF.singleton x) in
  H.iter (fun x -> function
      | At _ -> ()
      | From (_, y) -> declare x; declare y
      | Between (y, z) -> declare x; declare y; declare z) where;
  let add x x' = printf "eq %s %s@." x x'; UF.union (H.find uf x) (H.find uf x') in
  (* let add x x' = if x < x' then add x x' in *)
  let eq x = function
    | At _ -> ()
    | Between (y, z) ->
        let test = function
          | Between (y', z') when y = y' && z<>z' -> add z z'
          | Between (y', z') when z = z' && y<>y' -> add y y'
          | Between (y', z') when y = z' && z<>y' -> add z y'
          | Between (y', z') when y' = z && z'<>y -> add z' y
          | _ -> () in
        List.iter test (H.find_all where x)
    | From (d, y) ->
        let test x' = function
          | From (d', y') when d = d' && x=x' && y<>y' -> add y y'
          | From (d', y') when d = d' && x<>x' && y=y' -> add x x'
          | From (d', y') when d = opp d' && x<>y' && y=x' -> add x y'
          | From (d', y') when d = opp d' && x=y' && y<>x' -> add x' y
          | _ -> () in
        H.iter test where
  in
  H.iter eq where;
  fun x -> UF.get (H.find uf x)

let () =
  let set x = function
    | At p -> H.add memo (repr x) p
    | _ -> () in
  H.iter set where

(* let from_ = H.create 16 *)
(* let other_side = H.create 16 *)
(* let () = *)
(*   let add x = function *)
(*     | At _ -> () *)
(*     | From ((i,j), y) -> *)
(*         if not (H.mem where y) then H.add from_ y ((-i,-j),x) *)
(*     | Between (y, z) -> *)
(*         if not (H.mem where y) then H.add other_side y (z, x); *)
(*         if not (H.mem where z) then H.add other_side z (y, x) *)
(*   in *)
(*   H.iter add where *)

let rec solve x =
  let x = repr x in
  try H.find memo x with Not_found ->
  let p = match H.find where x with
  | From ((di, dj), y) -> let i,j = solve y in i+di, j+dj
  | Between (y, z) -> let i1,j1 = solve y and i2,j2 = solve z in
                      (i1+i2)/2, (j1+j2)/2
  | exception Not_found -> raise Not_found
(*
  eprintf "look in other side for %s@." x;
  (match H.find other_side x with
  | (y, z) ->
      let iy,jy = solve y and iz,jz = solve z in
      iy + 2 * (iz-iy), jy + 2 * (jz - jy)
  | exception Not_found ->
  eprintf "look in from_ for %s@." x;
  (match H.find from_ x with
  | (di,dj), y -> let i,j = solve y in i+di, j+dj
  | exception Not_found ->
      eprintf "no instruction for %s@." x; exit 1
  ))
*)
  in
  H.add memo x p;
  p

let () = printf "SHOVEL is at %a@." Grid.print_position (solve "SHOVEL")
let test x = printf "%s is at %a@." x Grid.print_position (solve x)

let () =
  let defined x = H.mem memo (repr x) in
  let value x = H.find memo (repr x) in
  let set x p =
    if x = "X" then (printf "X at %a@." print_position p; exit 0);
    printf "set %s@." x;
    H.add memo (repr x) p; in
  let simplify x = function
    | From ((di,dj), y) when defined x && not (defined y) ->
        let i,j = value x in set y (i-di,j-dj)
    | From ((di,dj), y) when defined y && not (defined x) ->
        let i,j = value y in set x (i+di,j+dj)
    | Between (y, z) when defined y && defined z && not (defined x) ->
        let i1,j1 = value y and i2,j2 = value z in
        set x ((i1+i2)/2, (j1+j2)/2)
    | Between (y, z) when defined x && defined y && not (defined z) ->
        let i1,j1 = value y and i2,j2 = value x in
        set z (i1+2*(i2-i1), j1+2*(j2-j1))
    | Between (y, z) when defined x && defined z && not (defined y) ->
        let i1,j1 = value z and i2,j2 = value x in
        set y (i1+2*(i2-i1), j1+2*(j2-j1))
    | _ -> ()
   in
   while true do
     H.iter simplify where;
     (* H.iter (fun x _ -> try ignore (solve x) with Not_found -> ()) where; *)
   done;
  (* let show x _ = if not (defined x) then printf "remains: %s@." x in *)
  (* H.iter show where *)
   ()

(* let () = *)
(*   ignore (simplify ()); *)
(*   let print fmt x = match H.find memo x with *)
(*     | i,j -> fprintf fmt "%d,%d" i j *)
(*     | exception Not_found -> fprintf fmt "%s" x in *)
(*   let show x = function *)
(*     | From ((i,j),y) -> printf "%a is %d,%d from %a@." print x i j print y *)
(*     | Between (y, z) -> printf "%a is between %a and %a@." print x print y print z *)
(*   in *)
(*   H.iter show where; *)
(*   exit 0 *)

(*
let test x = printf "%s is at %a@." x Grid.print_position (solve x)
let () = test "GRM"

let () = printf "X is at %a@." Grid.print_position (solve "X")
*)


(* let () = printf "X is at %a@." Grid.print_position (solve "X") *)
