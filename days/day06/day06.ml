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

let part_one input =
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

let () =
  let input = Aoc_2026.Utils.read_stdin_lines () in
  let p1_res = part_one input in
  Printf.printf "Part 1 solution: %d\n" p1_res
(*let p2_res = part_two input in
  Printf.printf "Part 2 solution: %d\n" p2_res*)
