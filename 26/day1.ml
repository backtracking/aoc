
open Lib
open Format

let occ = H.create 16
let add v = H.replace occ v (try H.find occ v + 1 with Not_found -> 1)
let add s = add (int_of_string s)
let () = iter_lines stdin add

module PQ = Pqueue.MakeMax(struct type t = int*int let equal=(=) let compare=compare end)
let pq = PQ.create ()
let () = H.iter (fun v n -> PQ.add pq (n, v)) occ

let k = 3
let () =
  let ans = ref 1 in
  for _ = 1 to k do
    let n, v = PQ.get_max_elt pq in
    PQ.remove_max pq;
    printf "%d: %d occurrences@." v n;
    ans := !ans * v
  done;
  printf "answer = %d@." !ans


