let char_2_waypoint = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> -1

let part_one =
  let pattern = read_line () |> String.to_seq |> List.of_seq in

  (* arguments: current position, input character *)
  let advance a b =
    let current_mod = a mod 6 in
    let target_mod = char_2_waypoint b in

    let target_val = if target_mod <= current_mod then target_mod + 6 else target_mod in
    let diff = target_val - current_mod in
    a + diff
  in

  List.fold_left advance 0 pattern


let () =
  print_string "Part 1 solution: ";
  print_int part_one;
  print_newline ();
