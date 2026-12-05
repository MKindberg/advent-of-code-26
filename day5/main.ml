let read_lines path = In_channel.with_open_text path In_channel.input_lines

module IntSet = Set.Make (Int)

let buttons =
  read_lines "input" |> List.hd |> String.split_on_char ' '
  |> List.map (fun s -> s |> String.drop_first 1 |> String.drop_last 1)

let press_button num button =
  match button with
  | s when String.contains s '*' -> num * int_of_string (String.drop_first 1 s)
  | s when String.contains s '/' -> num / int_of_string (String.drop_first 1 s)
  | s when String.contains s '-' ->
      String.replace_all ~sub:(String.take_first 1 s) ~by:(String.take_last 1 s)
        (string_of_int num)
      |> int_of_string
  | "oct" -> Printf.sprintf "%o" num |> int_of_string
  | "bksp" -> num / 10
  | s -> (num * 10) + int_of_string s

let press_buttons n buttons =
  List.fold_left
    (fun acc e -> acc |> IntSet.add (press_button n e))
    IntSet.empty buttons

let rec press_buttons_rec1 depth n buttons =
  if depth = 3 then IntSet.empty
  else
    let next = press_buttons n buttons in
    IntSet.fold
      (fun e acc -> IntSet.union acc (press_buttons_rec1 (depth + 1) e buttons))
      next next

let nums = press_buttons_rec1 0 0 buttons
let () = IntSet.fold ( + ) nums 0 |> Printf.printf "%d\n"

let rec press_buttons_rec2 total n buttons =
  if n > 9999 || IntSet.mem n total then total
  else
    let next = press_buttons n buttons in
    IntSet.fold
      (fun e acc -> press_buttons_rec2 acc e buttons)
      next (IntSet.add n total)

let nums = press_buttons_rec2 IntSet.empty 0 buttons
let () = IntSet.fold ( + ) nums 0 |> Printf.printf "%d\n"
