open Aoc_2026.Utils

type instruction =
  | Immediate of int * int
  | Offset of int * int * string
  | Between of string * string
  (* VecOffset(A,B) === the position of B + vector (A, B), vector (A,B) is the vector connecting A and B*)
  | VecOffset of string * string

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
  | Between (a, b) -> Printf.printf "Between (%s, %s)\n" a b
  | VecOffset (a, b) -> Printf.printf "VecOffset (%s, %s)\n" a b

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
let vector (a, b) (c, d) = (c - a, d - b)

let genearte_inverses tag instruction =
  match instruction with
  | Immediate (_, _) -> []
  | Offset (dx, dy, other) -> [ (other, Offset (dx, dy, tag)) ]
  | Between (e, b) -> [ (b, VecOffset (e, tag)); (e, VecOffset (b, tag)) ]
  | _ -> failwith "Unexpected instruction to invert!"

let find target lines =
  let state = Hashtbl.create 1000 in
  let add_line_to_state line =
    let tag, inst = parse_line line in
    let to_insert = (tag, inst) :: genearte_inverses tag inst in

    List.iter
      (fun (t, i) ->
        match Hashtbl.find_opt state t with
        | Some prev_insts -> Hashtbl.replace state t (i :: prev_insts)
        | None -> Hashtbl.replace state t [ i ])
      to_insert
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
  let ( let* ) = Option.bind in
  let rec solver tag closed =
    if StringSet.mem tag closed then None
    else
      let insts =
        match Hashtbl.find_opt state tag with
        | Some k -> k
        | None -> Printf.sprintf "Tag not found: %s" tag |> failwith
      in

      let new_closed = StringSet.add tag closed in
      let solve t = solver t new_closed in
      let eval = function
        | Immediate (x, y) -> Some (x, y)
        | Offset (dx, dy, from) ->
            let* p = solve from in
            Some (add_pair p (dx, dy))
        | Between (a, b) ->
            let* pa = solve a in
            let* pb = solve b in
            Some (pos_between pa pb)
        | VecOffset (a, b) ->
            let* pb = solve b in
            let* pa = solve a in
            Some (add_pair pb (vector pa pb))
      in
      let res = List.find_map eval insts in
      match res with
      | None -> failwith (Printf.sprintf "Res was none for tag: %s" tag)
      | Some k ->
          let a, b = k in
          Hashtbl.replace state tag [ Immediate (a, b) ];
          Some k
  in
  let a, b = solver target StringSet.empty |> Option.get in

  Printf.sprintf "%d,%d" a b

let part_one lines = find "SHOVEL" lines
let part_two lines = find "X" lines

let () =
  let lines = read_stdin_lines () in
  let p1_res = part_one lines in
  Printf.printf "Part 1 solution: %s\n" p1_res;

  let p2_res = part_two lines in
  Printf.printf "Part 2 solution: %s\n" p2_res
