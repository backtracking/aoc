
open Format
open Lib

type cond =
  | Always
  | IfLt of int
  | IfGt of int
type stmt =
  | Add of int * cond
  | Sub of int * cond

let pgm =
  let l = ref [] in
  let add s = l := s :: !l in
  let parse s =
    try Scanf.sscanf s "acc = acc + %d if acc < %d" (fun x y ->
    add (Add (x, IfLt y))) with _ ->
    try Scanf.sscanf s "acc = acc + %d if acc > %d" (fun x y ->
    add (Add (x, IfGt y))) with _ ->
    try Scanf.sscanf s "acc = acc + %d" (fun x ->
    add (Add (x, Always))) with _ ->
    try Scanf.sscanf s "acc = %d - acc if acc < %d" (fun x y ->
    add (Sub (x, IfLt y))) with _ ->
    try Scanf.sscanf s "acc = %d - acc if acc > %d" (fun x y ->
    add (Sub (x, IfGt y))) with _ ->
    try Scanf.sscanf s "acc = %d - acc" (fun x ->
    add (Sub (x, Always))) with _ -> assert false
  in
  iter_lines stdin parse;
  List.rev !l

let condition acc = function
  | IfLt y -> acc < y
  | IfGt y -> acc > y
  | Always -> true

let rec exec acc = function
  | [] -> acc
  | Add (x, c) :: sl when condition acc c -> exec (acc + x) sl
  | Add _      :: sl -> exec acc sl
  | Sub (x, c) :: sl when condition acc c -> exec (x - acc) sl
  | Sub _      :: sl -> exec acc sl

let ans = exec 2026 pgm
let () = printf "id = %d@." ans
