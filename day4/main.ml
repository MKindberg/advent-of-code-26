let read_lines path = In_channel.with_open_text path In_channel.input_lines

let rec apply code instruction =
  let c = Queue.pop code in
  match instruction with
  | [] -> true
  | i :: ri when c = i || i = '?' ->
      apply
        (Queue.push c code;
         code)
        ri
  | i :: ri when c = '?' ->
      apply
        (Queue.push i code;
         code)
        ri
  | _ -> false

let rec try_prefix len code =
  if apply (List.take len code |> List.to_seq |> Queue.of_seq) code then len
  else try_prefix (len + 1) code

let codes =
  read_lines "input" |> List.map (fun s -> s |> String.to_seq |> List.of_seq)

let _ =
  codes
  |> List.map (try_prefix 1)
  |> List.fold_left ( + ) 0 |> Printf.printf "%d\n"

let _ = codes |> List.flatten |> try_prefix 1 |> Printf.printf "%d\n"
