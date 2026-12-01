let read_lines path =
  In_channel.with_open_text path In_channel.input_lines

let groups = read_lines "input" |>
    List.map int_of_string |>
    List.sort compare |>
    List.to_seq |>
    Seq.group (=) |>
    Seq.map List.of_seq |>
    List.of_seq |>
    List.map (fun i -> List.hd i, List.length i)

let () = groups |>
    List.sort (fun a b -> compare (snd b) (snd a)) |>
    List.map fst |>
    List.take 3 |>
    List.fold_left Int.mul 1 |>
    Printf.printf "%d\n"

let () = groups |>
    List.sort (fun a b -> compare (snd a) (snd b)) |>
    List.map fst |>
    List.take 3 |>
    List.fold_left Int.mul 1 |>
    Printf.printf "%d\n"
