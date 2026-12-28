open Aoc_2026.Utils

type instruction =
  | Immediate of int * int
  | Offset of int * int * string
  | Between of string * string
  | Equiv of string

module StringSet = Set.Make (String)

(* Idea from yesterday:

These two rules:
- BH is between CFBNGG and QDFJQ
- BH is between X and QDFJQ
can generate into: CFBNGG = X
  *)

let add_pair (a, b) (c, d) = (a + c, b + d)

let debug_print_inst = function
  | Immediate (a, b) -> Printf.printf "Immediate (%d, %d)\n" a b
  | Offset (a, b, c) -> Printf.printf "Offset (%d, %d, %s)\n" a b c
  | Between (a, b) -> Printf.printf "Offset (%s, %s)\n" a b
  | Equiv a -> Printf.printf "Equiv (%s)\n" a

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

let find target lines =
  let state = Hashtbl.create 1000 in
  let add_line_to_state line =
    let tag, inst = parse_line line in
    match Hashtbl.find_opt state tag with
    | Some prev_insts -> Hashtbl.replace state tag (inst :: prev_insts)
    | None -> Hashtbl.replace state tag [ inst ]
  in

  lines
  |> List.filter (fun s -> String.is_empty s |> not)
  |> List.iter add_line_to_state;

  (*
  Hashtbl.iter
    (fun tag inst ->
      Printf.printf "Tag %s has value: " tag;
      debug_print_inst inst)
    state;
  *)
  let rec sat tag closed =
    let insts =
      match Hashtbl.find_opt state tag with
      | Some k -> k
      | None -> Printf.sprintf "Tag not found: |%s|" tag |> failwith
    in
    let string_set_pass = StringSet.add tag closed in
    let res =
      List.find_map
        (fun inst ->
          if StringSet.mem tag closed then None
          else
            Some
              (match inst with
              | Immediate (a, b) -> (a, b)
              | Offset (dx, dy, from) ->
                  add_pair (sat from string_set_pass) (dx, dy)
              | Between (a, b) ->
                  pos_between (sat a string_set_pass) (sat b string_set_pass)
              | Equiv other -> sat other string_set_pass))
        insts
    in
    match res with
    | None -> failwith (Printf.sprintf "Res was none for tag: %s" tag)
    | Some k ->
        let a, b = k in
        Hashtbl.replace state tag [ Immediate (a, b) ];
        k
  in
  let a, b = sat target StringSet.empty in

  Printf.sprintf "%d,%d" a b

let part_one lines = find "SHOVEL" lines
let part_two lines = find "X" lines

let () =
  let lines = read_stdin_lines () in
  let p1_res = part_one lines in
  Printf.printf "Part 1 solution: %s\n" p1_res;

  let p2_res = part_two lines in
  Printf.printf "Part 2 solution: %s\n" p2_res
