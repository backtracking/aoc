
open Format
open Lib

module S = Set.Make(Int)

let barcode s =
  if String.for_all ((=) '?') s then 1 else
  let pos = H.create 16 in
  let add i c = if c <> '?' then
    H.replace pos c (i :: try H.find pos c with Not_found -> []) in
  String.iteri add s;
  let d = H.length pos in
  if d <= 1 then 1 else
  let rec find m =
    let add c lc s =
      let sc = List.fold_left (fun sc p -> S.add (p mod m) sc) S.empty lc in
      if S.disjoint s sc then S.union s sc else raise Exit in
    try let _ = H.fold add pos S.empty in m with Exit -> find (m+1)
  in
  find 2

let barcode s =
  printf "s = %S => " s;
  let len = barcode s in
  printf "%d@." len;
  len

let () =
  let b = Buffer.create 1024 in
  iter_lines stdin (Buffer.add_string b);
  printf "=> %d@." (Buffer.contents b |> barcode)


