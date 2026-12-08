
open Format
open Lib

type id = string
type point = int * int
type instr =
  | At of point
  | From of point * id
  | Between of id * id

let where: (id, instr) H.t = H.create 1024
let add x i = H.add where x i

let parse_line s =
  let point s = match split_strings ~sep:',' s with
    | [x;y] -> int_of_string x, int_of_string y
    | _ -> assert false in
  match split_strings s with
  | [x; "is"; "at"; p] -> add x (At (point p))
  | [x; "is"; "between"; y; "and"; z] -> add x (Between (y, z))
  | [x; "is"; d; "from"; y] -> let i,j as d = point d in add x (From (d, y));
  | _ -> assert false

let () = iter_lines stdin parse_line

let solve = memo (fun solve x -> match H.find where x with
  | At p ->
      p
  | From ((di, dj), y) ->
      let i,j = solve y in i+di, j+dj
  | Between (y, z) ->
      let i1,j1 = solve y and i2,j2 = solve z in (i1+i2)/2, (j1+j2)/2
  | exception Not_found ->
      assert false (* part 2 *)
  )

let () = printf "SHOVEL is at %a@." Grid.print_position (solve "SHOVEL")
