(* Reads standard input for a list of new-line seperated ints. *)
let read_ints () =
  let rec loop accum =
    match read_int_opt() with
    | Some n -> loop (n :: accum)
    | None | exception End_of_file -> List.rev accum
  in 
  loop []

(* String to a list of chars *)
let chars s = 
  String.to_seq s |> List.of_seq
