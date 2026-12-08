
open Format
open Lib

let seed = Scanf.sscanf (read_line ()) "Seed: %s" Fun.id
let () = printf "seed = %S@." seed
let start = Scanf.sscanf (read_line ()) "Password start: %d" Fun.id
let len = Scanf.sscanf (read_line ()) "Password length: %d" Fun.id
let () = printf "start = %d, length = %d@." start len

let b = Buffer.create (start + len)
let () = Buffer.add_string b seed

let step i =
  for j = 2*i-2 downto i-1 do
    Buffer.add_char b (Buffer.nth b j)
  done

let () =
  let i = ref 1 in
  while Buffer.length b <= start+len do
    step !i;
    printf "step %d => %s@." !i (Buffer.contents b);
    incr i
  done;
  printf "password = %s@." (Buffer.sub b (start-1) len)

