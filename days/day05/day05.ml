let append a current_val = (10 * current_val) + a
let multiply a current_val = current_val * a
let divide a current_val = current_val / a

let replace a b current_val =
  let rec loop v accum =
    let digit = v mod 10 in
    let append_digit = if digit = a then b else digit in
    let accum = append_digit :: accum in
    if v < 10 then accum else loop (v / 10) accum
  in
  List.fold_left (fun accum k -> (accum * 10) + k) 0 (loop current_val [])

let oct current_val =
  let str = Printf.sprintf "%o" current_val in
  int_of_string str

let backspace current_val = current_val / 10
let strip_brackets s = String.sub s 1 (String.length s - 2)

let parse_operator s =
  let s = strip_brackets s in
  match s with
  | "bksp" -> backspace
  | "oct" -> oct
  | _ -> (
      match s.[0] with
      | '*' -> multiply (int_of_string (String.make 1 s.[1]))
      | '/' -> divide (int_of_string (String.make 1 s.[1]))
      | _ ->
          if String.length s = 1 then append (int_of_string s)
          else
            let a = int_of_string (String.make 1 s.[0]) in
            let b = int_of_string (String.make 1 s.[3]) in
            replace a b)

let part_one input =
  let splat = String.split_on_char ' ' input in
  let operators = List.map parse_operator splat in
  let unique : (int, unit) Hashtbl.t = Hashtbl.create 2000 in
  let rec bfs current_val depth =
    Hashtbl.replace unique current_val ();
    if depth < 3 then
      List.iter (fun op -> bfs (op current_val) (depth + 1)) operators
  in

  bfs 0 0;
  Hashtbl.fold (fun key _ acc -> key + acc) unique 0

let () =
  let input = read_line () in
  let p1_res = part_one input in
  Printf.printf "Part 1 solution: %d\n" p1_res
