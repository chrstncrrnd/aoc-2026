(* Reads standard input for a list of new-line seperated ints. *)
let read_ints () =
  let rec loop accum =
    match read_int_opt () with
    | Some n -> loop (n :: accum)
    | None | (exception End_of_file) -> List.rev accum
  in
  loop []

(* String to a list of chars *)
let chars s = String.to_seq s |> List.of_seq

(* Reads standard input into a list of lines *)
let read_stdin_lines () =
  let rec loop accum =
    match read_line () with
    | exception End_of_file -> List.rev accum
    | line -> (
        match String.trim line with "" -> loop accum | l -> loop (l :: accum))
  in
  loop []

module PairSet = Set.Make (struct
  type t = int * int

  let compare (a1, b1) (a2, b2) =
    match Int.compare a1 a2 with 0 -> Int.compare b1 b2 | c -> c
end)

let pair_of_list = function
  | [ a; b ] -> (a, b)
  | _ -> invalid_arg "pair_of_list_exn: expected exactly 2 elements"
