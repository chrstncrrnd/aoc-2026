open Aoc_2026.Utils

let rev s =
  let n = String.length s in
  String.init n (fun i -> s.[n - 1 - i])

let get_pass seed p_start p_len =
  (* n is the iteration number *)
  let seed_len = String.length seed in
  let ind = p_start + p_len - seed_len in
  let n = (-1. +. sqrt (1. +. (8. *. float_of_int ind))) /. 2. in
  let n = Float.ceil n |> int_of_float in

  let iter_string = ref seed in
  let i = ref 1 in

  while String.length !iter_string < (2 * n) - 1 do
    let aux = String.sub !iter_string (!i - 1) !i |> rev in
    iter_string := !iter_string ^ aux;
    i := !i + 1
  done;

  let block_start_read = p_start - seed_len - (n * (n - 1) / 2) in
  let start_read = (2 * n) - block_start_read in

  String.sub !iter_string (start_read - p_len) p_len |> rev

let part_one seed p_start p_len = get_pass seed p_start p_len

let part_two seed p_start p_len =
  get_pass seed (p_start + 100000000000000) p_len

let () =
  let lines = read_stdin_lines () in
  let seed =
    List.nth lines 0 |> String.split_on_char ' ' |> fun c -> List.nth c 1
  in

  let p_start =
    List.nth lines 1 |> String.split_on_char ' ' |> fun c ->
    List.nth c 2 |> int_of_string
  in

  let p_len =
    List.nth lines 2 |> String.split_on_char ' ' |> fun c ->
    List.nth c 2 |> int_of_string
  in

  let p1_res = part_one seed p_start p_len in
  Printf.printf "Part 1 solution: %s\n" p1_res;
  let p2_res = part_two seed p_start p_len in
  Printf.printf "Part 2 solution: %s\n" p2_res
