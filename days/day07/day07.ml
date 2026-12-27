type instruction =
  | Immediate of int * int
  | Offset of int * int * string
  | Between of string * string

open Aoc_2026.Utils

let add_pair (a, b) (c, d) = (a + c, b + d)

let debug_print_inst = function
  | Immediate (a, b) -> Printf.printf "Immediate (%d, %d)\n" a b
  | Offset (a, b, c) -> Printf.printf "Offset (%d, %d, %s)\n" a b c
  | Between (a, b) -> Printf.printf "Offset (%s, %s)\n" a b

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

let pos_between (a, b) (c, d) = ((a + c) / 2, (b + d) / 2)

let part_one () =
  let state = Hashtbl.create 1000 in
  let add_line_to_state line =
    let tag, inst = parse_line line in
    Hashtbl.replace state tag inst
  in

  read_stdin_lines ()
  |> List.filter (fun s -> String.is_empty s |> not)
  |> List.iter add_line_to_state;
  (*
  Hashtbl.iter
    (fun tag inst ->
      Printf.printf "Tag %s has value: " tag;
      debug_print_inst inst)
    state;
*)
  let rec sat tag =
    let inst = Hashtbl.find_opt state tag in
    let inst = Option.get inst in
    let res =
      match inst with
      | Immediate (a, b) -> (a, b)
      | Offset (dx, dy, from) -> add_pair (sat from) (dx, dy)
      | Between (a, b) -> pos_between (sat a) (sat b)
    in
    let a, b = res in
    Hashtbl.replace state tag (Immediate (a, b));
    res
  in
  let a, b = sat "SHOVEL" in

  Printf.sprintf "%d,%d" a b

let () =
  let p1_res = part_one () in
  Printf.printf "Part 1 solution: %s\n" p1_res
