let read_lines path = In_channel.with_open_text path In_channel.input_lines
let input = read_lines "input"
let seed = Scanf.sscanf (List.hd input) "Seed: %s%!" Fun.id
let input = input |> List.drop 1
let start = Scanf.sscanf (List.hd input) "Password start: %d%!" Fun.id
let input = input |> List.drop 1
let len = Scanf.sscanf (List.hd input) "Password length: %d%!" Fun.id

let rec gen step max word =
  if List.length word >= max then word
  else
    gen (step + 1) max
      (word @ (word |> List.drop (step - 1) |> List.take step |> List.rev))

let _ =
  seed |> String.to_seq |> List.of_seq
  |> gen 1 (start + len)
  |> List.drop (start - 1)
  |> List.take len |> List.to_seq |> String.of_seq
