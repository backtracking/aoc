
open Lib
open Format

type button = int list

type machine = {
  target: string;
  buttons: button list;
  joltage: int list;
}

let print_machine fmt m =
  fprintf fmt "@[target = %s@\n" m.target;
  fprintf fmt "  buttons:";
  List.iter (fun b -> fprintf fmt " (%a)"
    (pp_print_list ~pp_sep:comma pp_print_int) b) m.buttons;
  fprintf fmt "@\n  joltage: %a"
    (pp_print_list ~pp_sep:comma pp_print_int) m.joltage;
  fprintf fmt "@]@."

let parse_machine s =
  let i = String.index_from s 0 ']' in
  let t = String.sub s 1 (i-1) in
  let j = String.index_from s i '{' in
  let b = String.sub s (i+2) (j-i-3) in
  let button b = String.sub b 1 (String.length b - 2) |> split_ints ~sep:',' in
  let b = split_strings ~sep:' ' b |> List.map button in
  let k = String.index_from s j '}' in
  let l = String.sub s (j+1) (k-j-1) |> split_ints ~sep:',' in
  { target = t;
    buttons = b;
    joltage = l; }

let machines = map_lines stdin parse_machine

(* all ways to obtain exactly the sum `n` with `k` numbers *)
let solve_int n k f =
  let rec solve acc n k =
    if k = 1 then f (n :: acc) else
    for x = 0 to n do solve (x :: acc) (n - x) (k - 1) done
  in
  if k = 0 then (if n = 0 then f []) else solve [] n k

let decomp = memo (fun decomp (n, k) ->
  if k = 0 then if n = 0 then [[]] else [] else
  if k = 1 then [[n]] else
  fold_int 0 (n+1) (fun x acc ->
    List.fold_left (fun acc s -> (x :: s) :: acc) acc
      (decomp (n - x, k - 1))) []
)

let solve_int n k f = List.iter f (decomp (n, k))

(* Fourier-Motzkin

   solves a system
     x + y + z + ... = n1
         y + z + ... = n2
     x +       + ... = n3
     ...
  with natural numbers
*)
type var = string
type ineq = (Q.t * var) list * Q.t (* ax+by+... <= n *)
let print_ineq fmt (vl, n) =
  let print_one fmt (q, v) = fprintf fmt "%a * %s" Q.pp_print q v in
  let pp_sep fmt () = fprintf fmt " +@ " in
  fprintf fmt "@[%a <= %a@]" (pp_print_list ~pp_sep print_one)
    vl Q.pp_print n

let rec clean : ineq list -> ineq list = function
  | [] -> []
  | ([q, v], c) :: il when q <> Q.one && q <> Q.minus_one ->
      let q, c = if q > Q.zero then Q.one, Q.div c q
                 else Q.minus_one, Q.div c (Q.neg q) in
      clean (([q, v], c) :: il)
  | (s1, c1) :: (s2, c2) :: il when s1 = s2 ->
      clean ((s1, Q.min c1 c2) :: il)
  | i :: il -> i :: clean il

(*  input: a set of equations x1+x2+...+xk = n
   output: a boolean indicating whether it is satisfiable *)
let fm ?(debug=false) (eql: (string list * int) list) =
  let pp_var fmt s = fprintf fmt "%s" s in
  let vars = H.create 16 in
  let add (vl, n) =
    List.iter (fun v -> H.replace vars v ()) vl;
    if debug then
      printf "  @[sum(%a) = %d@]@." (pp_print_list ~pp_sep:comma pp_var) vl n in
  List.iter add eql;
  let il = H.fold (fun v () acc -> ([Q.minus_one, v], Q.zero) :: acc) vars [] in
  let add_eq acc (vl, n) =
    let vl = List.sort Stdlib.compare vl in
    (List.map (fun v -> (Q.one,       v)) vl, Q.of_int    n) ::
    (List.map (fun v -> (Q.minus_one, v)) vl, Q.of_int (-n)) :: acc in
  let il = List.fold_left add_eq il eql in
  let rec solve (il: ineq list) =
    if debug then
      printf "@[<hov 2>solve:@\n%a@]@."
        (pp_print_list ~pp_sep:pp_force_newline print_ineq) il;
    if il = [] then true else (
    (* 1. for each variable, separate lower and upper bounds *)
    let vpos = H.create 16 in (* v <= sum + c *)
    let vneg = H.create 16 in (* v >= sum + c *)
    let addi (vl, n) =
      let rec add prev = function
        | [] -> ()
        | (q, v as e) :: next ->
            let sum = List.rev_append prev next in
            let sum = List.map (fun (q', x) -> Q.neg (Q.div q' q), x) sum in
            let i = sum, Q.div n q in
            if q > Q.zero then H.add vpos v i else H.add vneg v i;
            add (e :: prev) next in
      add [] vl in
    List.iter addi il;
    (* 2. select a variable v that minimizes #neg x #pos *)
    let v, sc =
      H.fold (fun v () (_, score as best) ->
          let nneg = List.length (H.find_all vneg v) in
          let npos = List.length (H.find_all vpos v) in
          if debug then printf "%s: %d neg, %d pos@." v nneg npos;
          let s = nneg * npos in
          if s < score then (v, s) else best)
        vars ("", max_int) in
    if debug then printf "select var %s (score %d)@." v sc;
    (* 3. remove variable v from the system *)
    H.remove vars v;
    let rec merge = function
      | [], [] -> []
      | [], sr -> List.map (fun (q, x) -> Q.neg q, x) sr
      | sl, [] -> sl
      | (ql, xl) :: sl, (qr, xr) :: sr when xl = xr ->
          let q = Q.sub ql qr in
          if q = Q.zero then merge (sl, sr) else (q, xl) :: merge (sl, sr)
      | (_, xl as el) :: sl, ((_, xr) :: _ as sr) when xl < xr ->
          el :: merge (sl, sr)
      | sl, (qr, xr) :: sr ->
          (Q.neg qr, xr) :: merge (sl, sr)
    in
    let newil =
      (H.find_all vneg v) |> List.fold_left (fun acc (sl, cl as l) ->
      (H.find_all vpos v) |> List.fold_left (fun acc (sr, cr as r) ->
         if debug then printf "merge %a and %a@." print_ineq l print_ineq r;
         (* sl + cl <= v <= sr + cr  =>  sl - sr <= cr - cl *)
         let c = Q.sub cr cl in
         (* printf "  c=%a@." Q.pp_print c; *)
         let l = merge (sl, sr) in
         if l = [] then
           if c >= Q.zero then acc else raise Exit
         else
           (l, c) :: acc
      ) acc) []  in
    let without acc (vl, _ as i) =
      let distinct (_, w) = w <> v in
      if List.for_all distinct vl then i :: acc else acc in
    let il = List.fold_left without newil il in
    let il = List.sort Stdlib.compare il in
    let il = clean il in
    solve il
  ) in
  try solve il with Exit -> false

(* test FM *)
(*
let () =
  assert (fm [["a"], 1; ["a"; "b"], 2]);
  assert (fm [["a"], 2; ["a"; "b"], 2]);
  assert (fm [["b"], 2; ["a"; "b"], 2]);
  assert (not (fm [["a"], 2; ["a"; "b"], 1]));
  assert (fm ~debug:true [["a";"b"], 3; ["a"; "c"], 4; ["b";"c"], 6]);
  exit 0;
  ()
(*
 buttons:
   a=(0,1,3) b=(0,3,4) c=(0,4) d=(2,3,4) e=(0,1,2) f=(0,1,3,4) g=(1,2,3,4)
  joltage: 17,19,27,35,35

  a+b+c+e+f = 17
  a+e+f+g   = 19
  d+e+g     = 27
  a+b+d+f+g = 35
  b+c+d+f+g = 35

  min fuel = 35
*)
let () =
  if fm ~debug:true [
    ["a"; "b"; "c"; "e"; "f" ], 17;
    ["a"; "e"; "f"; "g"   ], 19;
    ["d"; "e"; "g"     ], 27;
    ["a"; "b"; "d"; "f"; "g" ], 35;
    ["b"; "c"; "d"; "f"; "g" ], 35;
  ] then printf "YES@." else printf "NO@.";
  exit 0
*)

let fm ?(debug=false) (eql: (string list * int) list) =
  let pp_var fmt s = fprintf fmt "%s" s in
  let vars = H.create 16 in
  let add (vl, n) =
    List.iter (fun v -> H.replace vars v ()) vl;
    if debug then
      printf "  @[sum(%a) = %d@]@." (pp_print_list ~pp_sep:comma pp_var) vl n in
  List.iter add eql;
  let file = Filename.temp_file "lp" ".smt2" in
  let c = open_out file in
  let fmt = formatter_of_out_channel c in
  H.iter (fun v () -> fprintf fmt "(declare-fun %a () Int)@\n" pp_var v) vars;
  H.iter (fun v () -> fprintf fmt "(assert (<= 0 %a))@\n" pp_var v) vars;
  let pp_sep fmt () = fprintf fmt " +@ " in
  List.iter (fun (vl, s) ->
      fprintf fmt "(assert (= @[(+ %a)@] %d))@\n"
             (pp_print_list ~pp_sep:pp_print_space pp_var) vl s
    ) eql;
  fprintf fmt "(check-sat)@.";
  close_out c;
  (* let _ = Sys.command (sprintf "cat %s" file) in *)
  let e = Sys.command (sprintf "z3-4.14.1 %s | grep -q -w sat" file) in
  Sys.remove file;
  e = 0

let total = ref 0

let solve m =
  printf "%a@?" print_machine m;
  let targets = Array.of_list m.joltage in
  let buttons = Array.of_list m.buttons in
  let nc = Array.length targets in
  let nb = Array.length buttons in
  let eq = Array.make nc [] in
  buttons |> Array.iteri (fun b cl ->
    List.iter (fun c -> eq.(c) <- b :: eq.(c)) cl
  );
  let var i = "x" ^ string_of_int i in
  let eq = Array.mapi (fun i bl -> List.map var bl, targets.(i)) eq
           |> Array.to_list in
  let bl = fold_int 0 nb (fun b acc -> (var b) :: acc) [] in
  let rec solve fuel =
    printf "solve %d =>@." fuel;
    let eq = (bl, fuel) :: eq in
    if fm eq then (printf "OK@."; fuel) else (printf "NO@."; solve (fuel + 1))
  in
  let minf = List.fold_left max 0 m.joltage in
  printf "  min fuel = %d@." minf;
  let n = solve minf in
  printf "  => %d@." n;
  total += n

let () = List.iter solve machines; printf "total = %d@." !total

(*

let solve m =
  printf "%a@?" print_machine m;
  let target = Array.of_list m.joltage in
  let nc = Array.length target in
  let count c =
    List.fold_left (fun acc b -> acc + iverson (List.mem c b)) 0 m.buttons in
  let bc = Array.init nc (fun c -> count c, target.(c), c) in
  Array.sort Stdlib.compare bc;
  let buttons = Array.of_list m.buttons in
  let nb = Array.length buttons in
  let used = Array.make nb false in
  let counters = Array.map
    (fun (_, _, c) ->
      let l = ref [] in
      for b = 0 to nb - 1 do if not used.(b) then
        if List.mem c buttons.(b) then (used.(b) <- true; l := b :: !l)
      done;
      printf "  counter %d: buttons @[%a@]@."
        c (pp_print_list ~pp_sep:comma pp_print_int) !l;
      c, !l)
    bc in
  let push t n b = List.iter (fun c ->
    t.(c) <- t.(c) - n; if t.(c) < 0 then raise Exit) buttons.(b) in
  let best = ref max_int in
  let rec solve target cost i =
    if i = nc then ((* printf "solution => %d@." cost; *) best := min !best cost) else
    let c, bl = counters.(i) in
    (* printf "solving c=%d t=%d@." c target.(c); *)
    let nbc = List.length bl in
    solve_int target.(c) nbc (fun l ->
        let t = Array.copy target in
        try List.iter2 (push t) l bl;
            assert (t.(c) = 0);
            solve t (cost + target.(c)) (i+1)
        with Exit -> ()
      )
  in
  solve target 0 0;
  let n = !best in
  printf "  => %d@." n;
  total += n

let () = List.iter solve machines; printf "total = %d@." !total
*)

(*
module Cost = struct
  type t = int
  let zero = 0
  let add = (+)
  let compare = Int.compare
end

let solve m =
  printf "%a@?" print_machine m;
  let target = Array.of_list m.joltage in
  let zero = Array.map (fun _ -> 0) target in
  let push s acc b =
    let a = Array.copy s in
    try List.iter (fun i -> if a.(i) = 0 then raise Exit;
          a.(i) <- a.(i) - 1) b;
        ((), 1, a) :: acc
    with Exit -> acc in
  let module A = Astar(struct
    type t = int array
    let equal = (=)
    let hash = Hashtbl.hash
    let heuristic s = Array.fold_left max 0 s
                     (* = Manhattan distance to 0,0,... *)
    module Cost = Cost
    type move = unit
    let success s = s=zero
    let moves s = List.fold_left (push s) [] m.buttons
  end) in
  let _, p, _ = A.search target in
  let n = List.length p in
  printf "  => %d@." n;
  total += n

let () = List.iter solve machines; printf "total = %d@." !total
*)

(*
target = #####
  buttons: (0,1,3) (0,3,4) (0,4) (2,3,4) (0,1,2) (0,1,3,4) (1,2,3,
4)
  joltage: 17,19,27,35,35
  => 40
target = ###.#..#.
  buttons: (0,3,5,6,7,8) (0,2,6,7,8) (0,1,2,3,5,6) (2,4) (2,3,5,6,7,8) (1,3,
8) (3,4,5,6,7)
  joltage: 24,6,39,27,24,24,34,31,30
  => 57
target = #..#...
  buttons: (2,3,5) (2,3,4,5,6) (0,2,3,4,5,6) (3,5) (1) (1,2,5)
  joltage: 9,189,203,26,12,204,12
  => 215
target = #...##
  buttons: (0,2,3,4) (2,3) (0,1,3,4,5) (0,4,5)
  joltage: 198,7,198,205,198,20
  => 218
target = ..######
  buttons: (1,2,4,7) (4,5,7) (0,1,2,5,6,7) (0,1,4,5,6,7) (2,3) (2,4,
6)
  joltage: 20,36,33,5,28,24,20,40
  => 45
target = ..###.#.##
  buttons: (0,1,2,3,4,7,9) (0,3,4,7) (0,1,2,3,5,6,7,8,9) (1,2,4,5,6,7,8,
9) (0,1,2,5,9) (4,5,6) (1,3,5,6,7,9) (2,3,5,8,9) (0,1,2,3,5,6,8,
9)
  joltage: 165,65,76,185,156,98,69,159,64,85
  => 224
target = #..####.
  buttons: (0,1,2,3,5) (1,2,4,6,7) (0,3,4,5,6) (1,3) (0,3,5,6,7) (0,3) (1,2,
3,6,7) (2,5,7) (1,2,4,6)
  joltage: 67,60,57,96,29,60,65,49
  => 109
target = ..##.##..
  buttons: (0,2,6,7,8) (1,4,6,8) (1,7) (1,2,3,5,6,7,8) (2,6,7) (2,4) (1,2,3,
4,5,6,8) (0,2,3,4,5,6,7)
  joltage: 7,38,33,20,15,20,32,36,27
  => 51
target = #..#.#
  buttons: (0,1) (0,1,4) (2) (0,1,2) (4,5) (1,2,3,4) (0,1,2,
5) (4)
  joltage: 61,67,49,6,48,23
  => 91
target = .#.###
  buttons: (0,3,4) (0,1,2,4,5) (2,3,4) (1,3,4,5)
  joltage: 27,39,31,37,57,39
  => 57
target = #.####.#
  buttons: (3,5) (0,1,2,3,4,7) (1,5) (0,2,4,5,6) (0,1,3,5,7) (0,3,4,5,7) (4,
6,7)
  joltage: 217,216,24,210,41,209,21,224
  => 240
target = ##.#..####
  buttons: (0,1,2,3,4,5,6,9) (0,3,4,8,9) (1,5,6,7,8) (0,1,3,6,7) (0,1,2,3,4,
5,7,9) (2,4,7,8,9) (4,7) (2,3,5,7) (0,1,2,4,6,9) (0,2,4,5,6,9) (0,3,5,6,7,8,
9) (0,1,4,5,6,7) (1,4)
  joltage: 252,236,239,76,237,77,244,70,29,241


*)
