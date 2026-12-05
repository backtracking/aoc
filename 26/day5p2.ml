
open Format
open Lib

module S = Set.Make(Int)

type button =
  | Num of int
  | Mul of int
  | Div of int
  | Chg of int * int
  | Oct
  | Bksp

let buttons = ref []
let add_button s =
  Format.printf "s = %S@." s;
  let n = String.length s in
  let get i = int_of_string (String.sub s i 1) in
  let b = match s with
  | "[oct]" -> Oct
  | "[bksp]" -> Bksp
  | _ when s.[1] = '*' -> Mul (get 2)
  | _ when s.[1] = '/' -> Div (get 2)
  | _ when s.[2] = '-' -> assert (n=6); Chg (get 1, get 4)
  | _ -> assert (n=3); Num (get 1)
  in
  buttons := b :: !buttons
let () =
  input_line stdin |> split_strings |> List.iter add_button

let apply b d =
  let s = string_of_int d in
  let n = String.length s in
  (* printf "apply: s = %s, n = %d@." s n; *)
  match b with
  | Bksp ->
      (* printf "bksp@."; *)
      if n = 1 then 0 else int_of_string (String.sub s 0 (n-1))
  | Oct ->
      (* printf "oct@."; *)
      int_of_string (sprintf "%o" d)
  | Num x ->
      (* printf "num %d@." x; *)
      int_of_string (s ^ string_of_int x)
  | Mul x -> d * x
  | Div x -> d / x
  | Chg (x, y) ->
      (* printf "chg %d %d@." x y; *)
      let sub = string_of_int x and by = string_of_int y in
      int_of_string (String.replace_all ~sub ~by s)

let numbers = ref S.empty
let add d = numbers := S.add d !numbers
let visited = H.create 16

let rec visit d =
  if not (H.mem visited d) && String.length (string_of_int d) <= 4 then (
    H.add visited d ();
    add d;
    List.iter (fun b -> visit (apply b d)) !buttons
  )

let () =
  visit 0;
  let sum = S.fold (+) !numbers 0 in
  printf "sum = %d@." sum
