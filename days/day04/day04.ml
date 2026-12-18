let min_instructions line =
  let chars = Aoc_2026.Utils.chars line in
  let compatible len =
    let congruences = Array.make len '*' in
    List.for_all2
      (fun c ind ->
        if c == '?' then true
        else
          let congr_ind = ind mod len in
          let expected = congruences.(congr_ind) in
          congruences.(congr_ind) <- c;
          expected = c || expected = '*')
      chars
      (List.init (List.length chars) (fun x -> x))
  in

  let comp = ref false in
  let min_length = List.length (List.sort_uniq Char.compare chars) in
  let cur_len =
    ref (max (min_length - if List.mem '?' chars then 1 else 0) 1)
  in
  while not !comp do
    comp := compatible !cur_len;
    cur_len := !cur_len + 1
  done;
  !cur_len - 1

let part_one lines =
  List.fold_left (fun acc line -> acc + min_instructions line) 0 lines

let part_two lines = String.concat "" lines |> min_instructions

let () =
  let input = Aoc_2026.Utils.read_stdin_lines () in
  print_string "Part 1 solution: ";
  part_one input |> print_int;
  print_newline ();
  print_string "Part 2 solution: ";
  part_two input |> print_int;
  print_newline ()
