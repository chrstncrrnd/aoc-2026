module IntSet = Set.Make (Int)
open Aoc_2026.Utils

type loc = { x : int; y : int; value : int }

(* Graph of ints *)
module Graph : sig
  type t
  type vertex = int

  val create_empty : unit -> t
  val add_vertex : ?neighbours:vertex list -> t -> vertex -> unit

  (* Add an edge between two vertices *)
  val add_edge : t -> vertex -> vertex -> unit
  val neighbours : t -> vertex -> vertex list
  val remove_vertex : t -> vertex -> unit
  val remove_edge : t -> vertex -> vertex -> unit
  val length : t -> int
  val iter : (int -> int list -> unit) -> t -> unit
  val vertices : t -> int list
end = struct
  type vertex = int
  type t = (int, int list) Hashtbl.t

  let create_empty () = Hashtbl.create 100
  let neighbours graph v = Option.value (Hashtbl.find_opt graph v) ~default:[]

  let add_edge graph v1 v2 =
    Hashtbl.replace graph v1 (v2 :: neighbours graph v1);
    Hashtbl.replace graph v2 (v1 :: neighbours graph v2)

  let add_vertex ?neighbours:(ns = []) g v =
    if not (Hashtbl.mem g v) then Hashtbl.replace g v [];
    List.iter (add_edge g v) ns

  let remove_edge graph u v =
    Hashtbl.replace graph v (List.filter (fun x -> x <> u) (neighbours graph v));
    Hashtbl.replace graph u (List.filter (fun x -> x <> v) (neighbours graph u))

  let remove_vertex g v =
    let v_neighbours = neighbours g v in

    List.iter (remove_edge g v) v_neighbours;
    Hashtbl.remove g v

  let length = Hashtbl.length
  let iter = Hashtbl.iter
  let vertices g = Hashtbl.to_seq_keys g |> List.of_seq
end

let parse_input input =
  let graph = Graph.create_empty () in
  let parse_line line =
    let split_minus = String.split_on_char '-' line in
    let vertex = List.hd split_minus |> int_of_string in
    let neighbours =
      List.nth split_minus 1 |> String.split_on_char ','
      |> List.map int_of_string
    in
    Graph.add_vertex graph vertex ~neighbours
  in

  List.iter parse_line input;
  graph

let part_one graph =
  while Graph.length graph > 1 do
    let outer_edges = ref [] in
    Graph.iter
      (fun vertex neighbours ->
        if List.length neighbours < 4 then outer_edges := vertex :: !outer_edges)
      graph;

    List.iter
      (fun to_remove -> Graph.remove_vertex graph to_remove)
      !outer_edges
  done;

  let vertices = Graph.vertices graph in
  List.hd vertices

let part_two graph sol_1 =
  let corners = ref [] in
  Graph.iter
    (fun vertex neighbours ->
      if List.length neighbours < 3 then corners := vertex :: !corners)
    graph;

  (* a breadth-first search *)
  let path src dest =
    let visited = ref (IntSet.singleton src) in
    let q = Queue.create () in
    Queue.add (src, 0) q;

    let rec loop () =
      match Queue.take_opt q with
      | None -> None
      | Some (v, d) when v = dest -> Some d
      | Some (v, d) ->
          List.iter
            (fun n ->
              if not (IntSet.mem n !visited) then begin
                visited := IntSet.add n !visited;
                Queue.add (n, d + 1) q
              end)
            (Graph.neighbours graph v);
          loop ()
    in
    loop ()
  in

  (* Returns the solution set for a given vertex *)
  let set_sols refs vertex =
    let ls =
      List.map
        (fun reference -> Option.value (path reference.value vertex) ~default:0)
        refs
    in
    let is_sol (x_0, y_0) =
      List.for_all2
        (fun reference l ->
          abs (x_0 - reference.x) + abs (y_0 - reference.y) = l)
        refs ls
    in
    (* solutions are all the positions (x_k, y_k) that satisfy |x_k - x_0| + |y_k - y_0| = l_i for all i *)
    (* We start off looiking around a given point *)
    let l_1 = List.nth ls 1 in
    let x_1 = (List.nth refs 1).x in
    let y_1 = (List.nth refs 1).y in
    let candidates =
      List.init
        ((2 * l_1) + 1)
        (fun i ->
          let x = x_1 - l_1 + i in
          let r = l_1 - abs (x - x_1) in
          [ (x, y_1 + r); (x, y_1 - r) ])
      |> List.concat
    in
    List.filter is_sol candidates |> List.sort_uniq compare
  in

  (*
     Three points is not enough to uniquely determine the poisition of 2026, since we get 9 solutions.
     we can, however, use our part one solution which is the center of the grid and find the location of the
     corners too, giving us 3 + 1 + 4 = 8 reference points
  *)
  (*
  we want to solve the following system:
      |x - x_i| + |y - y_i| = l_i for i = 1, ... , 8
      solving for x, y
  *)
  let base_refs =
    [
      { x = 47; y = 30; value = 1 };
      { x = 29; y = 59; value = 2 };
      { x = 56; y = 35; value = 3 };
    ]
  in

  (* First of all, we find the possible locations for the center of the grid *)
  let center_set_sols = set_sols base_refs sol_1 in

  (* Since we know which verticies are the corners, we can use that to help us 
     filter all the possible locations for the center. We use the fact that either our center
     is already uniquely defined by the three given points, or lies on a  straight line of points. 
     If we only know it lies on a straight line of points, then we can move along that line, and
     and finding the unique point which sits on that line and is in the center of all the vertices.
     *)
  let explore_corner corner =
    let iter (x_, y_) =
      set_sols ({ x = x_; y = y_; value = sol_1 } :: base_refs) corner
    in
    let rec loop set_sols ret =
      match set_sols with
      | [] -> ret
      | k :: rest ->
          if List.length (iter k) > 0 then loop rest (k :: ret)
          else loop rest ret
    in
    loop center_set_sols [] |> List.to_seq |> PairSet.of_seq
  in

  let intersected =
    List.fold_left
      (fun acc c -> PairSet.inter acc (explore_corner c))
      (center_set_sols |> List.to_seq |> PairSet.of_seq)
      !corners
  in
  (* This is the position for the solution of part 1 *)
  let pos_sol_1 = PairSet.to_seq intersected |> List.of_seq |> List.hd in
  let sol_1_x = Pair.fst pos_sol_1 in
  let sol_1_y = Pair.snd pos_sol_1 in

  let new_refs =
    { x = Pair.fst pos_sol_1; y = Pair.snd pos_sol_1; value = sol_1 }
    :: base_refs
  in
  (* Once we have found the center, we can then find which vertex corresponds to which corner. *)

  let corner_coords =
    List.map (fun corner -> set_sols new_refs corner) !corners
  in

  let contains_coord ls coord =
    match List.find_opt (fun k -> k = coord) ls with
    | Some k -> true
    | None -> false
  in

  (* Find which vertex a given corner coordinate maps to *)
  let find_corner x_ y_ =
    let rec loop coords values =
      let candidate = List.hd values in
      if contains_coord (List.hd coords) (x_, y_) then candidate
      else loop (List.tl coords) (List.tl values)
    in
    loop corner_coords !corners
  in
  let corner_refs =
    [
      {
        x = sol_1_x - 20;
        y = sol_1_y - 20;
        value = find_corner (sol_1_x - 20) (sol_1_y - 20);
      };
      {
        x = sol_1_x - 20;
        y = sol_1_y + 20;
        value = find_corner (sol_1_x - 20) (sol_1_y + 20);
      };
      {
        x = sol_1_x + 20;
        y = sol_1_y - 20;
        value = find_corner (sol_1_x + 20) (sol_1_y - 20);
      };
      {
        x = sol_1_x + 20;
        y = sol_1_y + 20;
        value = find_corner (sol_1_x + 20) (sol_1_y + 20);
      };
    ]
  in
  (* Finally, we have a list of reference points which includes all the corners, the center and the original 3 *)
  let new_refs = new_refs @ corner_refs in
  let sol = set_sols new_refs 2026 in
  let x, y = List.hd sol in
  Printf.sprintf "%d,%d" x y

let () =
  let input = read_stdin_lines () in
  let p1_res = part_one (parse_input input) in
  Printf.printf "Part 1 solution: %d\n" p1_res;
  let p2_res = part_two (parse_input input) p1_res in
  Printf.printf "Part 2 solution: %s\n" p2_res
