open Aoc_2026.Utils
open Owl

type instruction =
  | Immediate of int * int
  | Offset of int * int * string
  | Between of string * string

module StringSet = Set.Make (String)

let add_pair (a, b) (c, d) = (a + c, b + d)

let debug_print_inst = function
  | Immediate (a, b) -> Printf.printf "Immediate (%d, %d)\n" a b
  | Offset (a, b, c) -> Printf.printf "Offset (%d, %d, %s)\n" a b c
  | Between (a, b) -> Printf.printf "Between (%s, %s)\n" a b

let parse_line line =
  let parse_immediate tokens =
    List.nth tokens 3 |> String.split_on_char ',' |> List.map int_of_string
    |> pair_of_list
    |> fun (a, b) -> Immediate (a, b)
  in

  let parse_offset tokens =
    let off_x, off_y =
      List.nth tokens 2 |> String.split_on_char ',' |> List.map int_of_string
      |> pair_of_list
    in

    let from = List.nth tokens 4 in
    Offset (off_x, off_y, from)
  in

  let parse_between tokens = Between (List.nth tokens 3, List.nth tokens 5) in

  let tokens =
    String.split_on_char ' ' line
    |> List.filter (fun s -> String.is_empty s |> not)
  in

  let inst =
    match List.nth tokens 2 with
    | "at" -> parse_immediate tokens
    | "between" -> parse_between tokens
    | _ -> parse_offset tokens
  in
  let tag = List.nth tokens 0 in
  (tag, inst)

let find target lines =
  let symbols = ref StringSet.empty in

  let instructions = Hashtbl.create 1000 in
  let add_line_to_state line =
    let tag, inst = parse_line line in

    let symbols_of = function
      | Immediate _ -> []
      | Offset (_, _, s) -> [ s ]
      | Between (a, b) -> [ a; b ]
    in

    symbols :=
      StringSet.add_seq (tag :: symbols_of inst |> List.to_seq) !symbols;

    let prev = Option.value (Hashtbl.find_opt instructions tag) ~default:[] in
    Hashtbl.replace instructions tag (inst :: prev)
  in

  lines
  |> List.filter (fun s -> String.is_empty s |> not)
  |> List.iter add_line_to_state;

  (* For a given symbol (e.g. "X" or "SHOVEL") it's index in the equation is given by its index in this list*)
  let symbols = StringSet.to_list !symbols |> List.sort String.compare in

  (* We end up with a matrix of m x n where m = number of equations * 2, n = number of symbols *)
  let m =
    2 * Hashtbl.fold (fun _ insts acc -> acc + List.length insts) instructions 0
  in
  let n = List.length symbols in

  let arr = Array.init (m * n) (fun _ -> 0.) in
  let row = ref 0 in
  let b_arr = Array.init m (fun _ -> 0.) in

  let insert_inst_eq tag inst =
    (* This should not fail *)
    let tag_ind = Option.get (List.find_index (fun s -> s = tag) symbols) in

    let apply_immediate (a, b) =
      Array.set arr ((!row * 2 * n) + tag_ind) 1.;
      Array.set arr ((((!row * 2) + 1) * n) + tag_ind) 1.;
      Array.set b_arr (!row * 2) (float_of_int a);
      Array.set b_arr ((!row * 2) + 1) (float_of_int b)
    in

    let apply_offset (dx, dy, other) =
      let other_ind =
        Option.get (List.find_index (fun s -> s = other) symbols)
      in
      Array.set arr ((!row * 2 * n) + tag_ind) 1.;
      Array.set arr ((!row * 2 * n) + other_ind) (-1.);

      Array.set arr ((((!row * 2) + 1) * n) + tag_ind) 1.;
      Array.set arr ((((!row * 2) + 1) * n) + other_ind) (-1.);

      Array.set b_arr (!row * 2) (float_of_int dx);
      Array.set b_arr ((!row * 2) + 1) (float_of_int dy)
    in
    let apply_between (a, b) =
      let a_ind = Option.get (List.find_index (fun s -> s = a) symbols) in
      let b_ind = Option.get (List.find_index (fun s -> s = b) symbols) in
      Array.set arr ((!row * 2 * n) + tag_ind) 2.;
      Array.set arr ((!row * 2 * n) + a_ind) (-1.);
      Array.set arr ((!row * 2 * n) + b_ind) (-1.);

      Array.set arr ((((!row * 2) + 1) * n) + tag_ind) 2.;
      Array.set arr ((((!row * 2) + 1) * n) + a_ind) (-1.);
      Array.set arr ((((!row * 2) + 1) * n) + b_ind) (-1.)
    in

    let apply_eq = function
      | Immediate (a, b) -> apply_immediate (a, b)
      | Offset (dx, dy, other) -> apply_offset (dx, dy, other)
      | Between (a, b) -> apply_between (a, b)
    in
    List.iter
      (fun i ->
        apply_eq i;
        row := !row + 1)
      inst
  in

  Hashtbl.iter insert_inst_eq instructions;

  let a = Mat.of_array arr m n |> Mat.get_slice [ [ 0; -1; 2 ]; [] ] in
  let b = Mat.of_array b_arr (m / 2) 2 in
  let x = Mat.dot (Linalg.D.pinv a) b in
  let target_ind = Option.get (List.find_index (fun s -> s = target) symbols) in
  let coord col = Mat.get x target_ind col |> Float.round |> int_of_float in

  Printf.sprintf "%d,%d" (coord 0) (coord 1)

let part_one lines = find "SHOVEL" lines
let part_two lines = find "X" lines

let () =
  let lines = read_stdin_lines () in
  let p1_res = part_one lines in
  Printf.printf "Part 1 solution: %s\n" p1_res;

  let p2_res = part_two lines in
  Printf.printf "Part 2 solution: %s\n" p2_res
