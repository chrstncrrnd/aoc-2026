let char_2_waypoint = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> -1

let part_one inp =
  let pattern = inp |> String.to_seq |> List.of_seq in

  (* arguments: current position, input character *)
  let advance a b =
    let current_mod = a mod 6 in
    let target_mod = char_2_waypoint b in

    let target_val =
      if target_mod <= current_mod then target_mod + 6 else target_mod
    in
    let diff = target_val - current_mod in
    a + diff
  in

  List.fold_left advance 0 pattern

let part_two inp =
  let pattern = inp |> String.to_seq |> List.of_seq in
  let freq_map = Hashtbl.create 6 in

  let insert_or_update elem =
    match Hashtbl.find_opt freq_map elem with
    | Some k -> Hashtbl.replace freq_map elem (k + 1)
    | None -> Hashtbl.add freq_map elem 1
  in

  (* Fill the frequency hashmap with frequencies from our input *)
  let rec fill_hashmap ls =
    match ls with
    | [] -> ()
    | x :: xs ->
        insert_or_update x;
        fill_hashmap xs
  in

  fill_hashmap pattern;

  let sum =
    List.fold_left
      (fun accum v -> accum + (6 * (Pair.snd v - 1)))
      0
      (Hashtbl.to_seq freq_map |> List.of_seq)
  in

  let colors = Hashtbl.to_seq_keys freq_map |> List.of_seq in
  let colors =
    List.sort (fun a b -> char_2_waypoint a - char_2_waypoint b) colors
  in

  let contains_r = List.nth colors 0 == 'r' in

  let colors_sorted =
    if contains_r then
      'r' :: List.take (List.length colors - 1) (List.rev colors)
    else List.rev colors
  in

  sum + part_one (String.of_seq (List.to_seq colors_sorted))

let () =
  let puzzle_input = read_line () in
  print_string "Part 1 solution: ";
  print_int (part_one puzzle_input);
  print_newline ();

  print_string "Part 2 solution: ";
  print_int (part_two puzzle_input);
  print_newline ()
