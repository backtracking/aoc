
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
  let point s = match split_strings ~sep:',' s with
    | [x;y] -> int_of_string x, int_of_string y
    | _ -> assert false in
  match split_strings s with
  | [x; "is"; "at"; p] -> add x (At (point p))
  | [x; "is"; "between"; y; "and"; z] -> add x (Between (y, z))
  | [x; "is"; d; "from"; y] -> let i,j as d = point d in add x (From (d, y))
  | _ -> assert false

let () = iter_lines stdin parse_line

let () =
  let file = "test.smt2" in
  let c = open_out file in
  let fmt = formatter_of_out_channel c in
  let vari s = "i_" ^ s in
  let varj s = "j_" ^ s in
  let declared = H.create 16 in
  let declare v = fprintf fmt "(declare-fun %s () Real)@\n" v in
  let declare v = if not (H.mem declared v) then (H.add declared v (); declare v) in
  let declare x = declare (vari x); declare (varj x) in
  let declare x = function
  | At _ -> declare x
  | From (_, y) -> declare x; declare y
  | Between (y, z) -> declare x; declare y; declare z in
  H.iter declare where;
  let eq1 v i (* v = i *) =
    fprintf fmt "(assert (= %s %d))@\n" v i in
  let eq2 v1 v2 d (* v1 = v2 + d *) =
    fprintf fmt "(assert (= %s (+ %s %d)))@\n" v1 v2 d in
  let eq3 v1 v2 v3 (* v1 = (v2+v3)/2 *) =
    fprintf fmt "(assert (= (* 2 %s) (+ %s %s)))@\n" v1 v2 v3 in
  let equation x = function
    | At (i,j) -> eq1 (vari x) i; eq1 (varj x) j
    | From ((di,dj), y) -> eq2 (vari x) (vari y) di; eq2 (varj x) (varj y) dj
    | Between (y, z) -> eq3 (vari x) (vari y) (vari z);
                        eq3 (varj x) (varj y) (varj z) in
  H.iter equation where;
  fprintf fmt "(check-sat)@.";
  fprintf fmt "(get-model)@.";
  close_out c;
  let _ = Sys.command (sprintf "z3-4.14.1 %s" file) in
  ()
