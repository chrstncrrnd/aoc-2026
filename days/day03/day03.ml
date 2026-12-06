type tree = { x : int; y : int }

let parse_trees inp =
  let rows = String.split_all ~sep:"\n" inp in
  let n = List.nth rows 0 |> String.length in
  let grid = List.map (fun l -> Aoc_2026.Utils.chars l) rows in

  let inner y x cell = if cell = '#' then { x; y } else { x = -1; y = -1 } in

  let trees = List.mapi (fun y row -> List.mapi (inner y) row) grid in
  Pair.make
    (List.filter (fun t -> t.x != -1 && t.y != -1) (List.flatten trees))
    n

let part_one parsed_trees n =
  let exists_at x y =
    match List.find_opt (fun t -> t.x = x && t.y = y) parsed_trees with
    | Some _ -> true
    | None -> false
  in

  let is_square x y diag =
    exists_at x (y + diag)
    && exists_at (x + diag) y
    && exists_at (x + diag) (y + diag)
  in

  let search_around_tree t =
    let x = t.x in
    let y = t.y in
    let from = max x y in
    let range = List.init (n - from - 1) (fun x -> x + 1) in

    List.fold_left
      (fun acc diag -> acc + if is_square x y diag then 1 else 0)
      0 range
  in

  List.fold_left (fun acc t -> acc + search_around_tree t) 0 parsed_trees

let () =
  let parsed, n = parse_trees (In_channel.input_all stdin) in
  print_string "Part 1 solution: ";
  print_int (part_one parsed n);
  print_newline ()
