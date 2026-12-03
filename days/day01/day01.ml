module PQMax = Pqueue.MakeMaxPoly(struct
  type 'a t = int * int
  let compare (p1, _) (p2, _) =  Int.compare p1 p2
end)


let part p input =
  let input = Aoc_2026.Utils.read_ints in
  let freq = Hashtbl.create (List.length input) in

  let insert_or_update elem =
    match Hashtbl.find_opt freq elem with
    | Some k -> Hashtbl.replace freq elem (if p == 1 then k + 1 else k - 1);
    | None -> Hashtbl.add freq elem (if p == 1 then 1 else -1);
  in

  (* Fill the frequency hashmap with frequencies from our input *)
  let rec fill_hashmap ls =
    match ls with
    | [] -> ()
    | x :: xs -> insert_or_update x; fill_hashmap xs
  in

  fill_hashmap input;

  (* Hashmap to our priority queue *)
  let pq = PQMax.of_list (List.map Pair.swap (List.of_seq (Hashtbl.to_seq freq))) in

  let rec take_n_max n = 
    match n with 
    | 0 -> []
    | k -> (Pair.snd (Option.value (PQMax.pop_max pq) ~default:(0,0))) :: (take_n_max (k - 1))
  in

  let top_3 = take_n_max 3 in
  (*List.iter (fun c -> Int.to_string c |> print_endline) top_3;*)
  List.fold_left ( * ) 1 top_3

let () =
  let input = Aoc_2026.Utils.read_ints in
  print_string "Part 1 solution: ";
  print_int (part 1 input);
  print_newline();
  print_string "Part 2 solution: ";
  print_int (part 2 input);
  print_newline();



