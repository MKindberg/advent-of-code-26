let read_lines path = In_channel.with_open_text path In_channel.input_lines

let col_to_idx = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith "Invalid letter"

let dist (a, b) = if a = b then 6 else Int.erem (b - a) 6

let total_dist l =
  Seq.zip (List.to_seq (0 :: l)) (List.to_seq l)
  |> Seq.map dist |> Seq.fold_left ( + ) 0

let input = read_lines "input" |> List.hd
let program = input |> String.to_seq |> Seq.map col_to_idx |> List.of_seq
let () = total_dist program |> Printf.printf "%d\n"

let sorted =
  program |> List.sort (Fun.flip compare) |> List.partition (fun a -> a = 0)
  |> fun (l1, l2) -> l1 @ l2

let () = total_dist sorted |> Printf.printf "%d\n"
