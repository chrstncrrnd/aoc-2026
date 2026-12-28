open Aoc_2026.Utils

type direction = Above | Below | Left | Right
type tile = Obstruction | Damaged | Trace of (direction * direction)

let debug_print_grid grid =
  let char_from_tile = function
    | Obstruction -> '#'
    | Damaged -> '.'
    | Trace (Above, Below) -> '|'
    | Trace (Left, Right) -> '-'
    | Trace (Below, Right) -> 'F'
    | Trace (Below, Left) -> '7'
    | Trace (Above, Right) -> 'L'
    | Trace (Above, Left) -> 'J'
    | misc -> failwith "Tile not recognised!\n"
  in
  Array.iter
    (fun line ->
      Array.iter (fun char -> char_from_tile char |> print_char) line;
      print_newline ())
    grid

let parse_input lines =
  let tile_from_char = function
    | '#' -> Obstruction
    | '.' -> Damaged
    | '|' -> Trace (Above, Below)
    | '-' -> Trace (Left, Right)
    | 'F' -> Trace (Below, Right)
    | '7' -> Trace (Below, Left)
    | 'L' -> Trace (Above, Right)
    | 'J' -> Trace (Above, Left)
    | misc -> Printf.sprintf "Tile not recognised! %c\n" misc |> failwith
  in

  let parse_line line =
    chars line |> Array.of_list |> Array.map tile_from_char
  in

  List.filter_map
    (fun line ->
      match String.trim line with "" -> None | l -> Some (parse_line l))
    lines
  |> Array.of_list

(* we assume that (x, y) is a valid position *)
let unique_placement (x, y) grid =
  if grid.(y).(x) <> Damaged then None
  else
    (* We always have a square grid *)
    let bound = Array.length grid in
    let exist_strong_conn_above () =
      match grid.(y - 1).(x) with
      | Trace (Above, Below) | Trace (Below, _) -> true
      | _ -> false
    in
    let exist_strong_conn_below () =
      match grid.(y + 1).(x) with
      | Trace (Above, Below) | Trace (Above, _) -> true
      | _ -> false
    in
    let exist_strong_conn_left () =
      match grid.(y).(x - 1) with
      | Trace (Left, Right) | Trace (_, Right) -> true
      | _ -> false
    in
    let exist_strong_conn_right () =
      match grid.(y).(x + 1) with
      | Trace (Left, Right) | Trace (_, Left) -> true
      | _ -> false
    in

    let weak_connection = function
      | Above -> y <> 0 && grid.(y - 1).(x) = Damaged
      | Below -> y <> bound - 1 && grid.(y + 1).(x) = Damaged
      | Left -> x <> 0 && grid.(y).(x - 1) = Damaged
      | Right -> x <> bound - 1 && grid.(y).(x + 1) = Damaged
    in

    (* returns if in the given direction there is a free or valid connection *)
    let strong_connection = function
      | Above -> y <> 0 && exist_strong_conn_above ()
      | Below -> y <> bound - 1 && exist_strong_conn_below ()
      | Left -> x <> 0 && exist_strong_conn_left ()
      | Right -> x <> bound - 1 && exist_strong_conn_right ()
    in

    let strong_conns =
      List.find_all strong_connection [ Above; Below; Left; Right ]
    in

    let weak_conns =
      List.find_all weak_connection [ Above; Below; Left; Right ]
    in

    if List.length strong_conns == 2 then
      let first_dir = List.nth strong_conns 0 in
      let second_dir = List.nth strong_conns 1 in
      Some (Trace (first_dir, second_dir))
    else
      (*if List.length strong_conns + List.length weak_conns == 2 then*)
      (* here we need to sort the lists and then just do the same as with previously (Some(Trace(...)))*)
      (* This then sorts out the weak and strong connections*)
      None

let compute_cost grid =
  let base_cost = function
    | Obstruction | Damaged -> 0
    | Trace (Above, Below) -> 2
    | Trace (Left, Right) -> 3
    | Trace (Below, Right) -> 5
    | Trace (Below, Left) -> 7
    | Trace (Above, Right) -> 11
    | Trace (Above, Left) -> 13
    | _ -> failwith "Base cost of unrecognised tile!"
  in

  let bound = Array.length grid in
  let cost = ref 0 in
  for y = 0 to bound - 1 do
    for x = 0 to bound - 1 do
      cost := !cost + (((x * 1000) + y) * base_cost grid.(y).(x))
    done
  done;

  !cost

let part_one grid =
  let modifications = ref true in
  let bound = Array.length grid in
  while !modifications do
    modifications := false;
    for y = 0 to bound - 1 do
      for x = 0 to bound - 1 do
        match unique_placement (x, y) grid with
        | None -> ()
        | Some placement ->
            grid.(y).(x) <- placement;
            modifications := true
      done
    done
  done;
  debug_print_grid grid;
  compute_cost grid

let () =
  let grid = read_stdin_lines () |> parse_input in
  let p1_res = part_one grid in
  Printf.printf "Part 1 solution: %d\n" p1_res
