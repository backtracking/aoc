
open Format
open Lib

let offset = 0
let offset = 100_000_000_000_000

let seed = Scanf.sscanf (read_line ()) "Seed: %s" Fun.id
let () = printf "seed = %S@." seed
let start = Scanf.sscanf (read_line ()) "Password start: %d" Fun.id
let len = Scanf.sscanf (read_line ()) "Password length: %d" Fun.id
let () = printf "start = %d, length = %d@." start len

let start = start + offset

type rope = { len: int; node: node }
and node =
  | Str of string
  | App of rope * rope
  | Mir of rope
  | Sub of rope * int
let str s = { len = String.length s; node = Str s }
let app r1 r2 = { len = r1.len + r2.len; node = App (r1, r2) }
let mir r = { len = r.len; node = Mir r }
let sub r ofs len = { len = len; node = Sub (r, ofs) }

let rec get r i =
  assert (0 <= i && i < r.len);
  match r.node with
  | Str s -> s.[i]
  | App (r1, r2) -> if i < r1.len then get r1 i else get r2 (i - r1.len)
  | Mir r1 -> get r1 (r.len - i - 1)
  | Sub (r1, ofs) -> get r1 (ofs + i)

let step i r =
  app r (mir (sub r (i-1) i))

let rec loop i r =
  (* if i mod 1000 = 0 then printf "step %d, len = %d@." i r.len; *)
  if r.len >= start+len then (
    printf "password = ";
    for j = start-1 to start-1+len-1 do printf "%c" (get r j) done;
    printf "@.";
    exit 0
  );
  loop (i + 1) (step i r)

let () = loop 1 (str seed)
