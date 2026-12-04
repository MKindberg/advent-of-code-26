let read_lines path = In_channel.with_open_text path In_channel.input_lines
let input = read_lines "input"
let string_to_chars s = s |> String.to_seq |> List.of_seq
let map = input |> List.map string_to_chars
let enumerate l = List.mapi (fun i e -> (i, e)) l

let to_coord e (row, acc) =
  match e with
  | _, '.' -> (row, acc)
  | col, '#' -> (row, (col, row) :: acc)
  | _ -> failwith "Invalid char"

let coords =
  map |> List.map enumerate |> enumerate
  |> List.map (fun (r, l) -> List.fold_right to_coord l (r, []))
  |> List.map snd

let map = map |> List.map Array.of_list |> Array.of_list

let has_coord m (x, y) =
  if y >= 0 && x >= 0 && y < Array.length m && x < (m.(0) |> Array.length) then
    m.(y).(x) |> Char.equal '#'
  else false

let squares map l =
  List.fold_left
    (fun acc a ->
      List.fold_left
        (fun bcc b ->
          let x1, y1 = a and x2, y2 = b in
          let dx = x2 - x1 and dy = y2 - y1 in
          if has_coord map (x1 - dy, y1 + dx) && has_coord map (x2 - dy, y2 + dx)
          then
            [ (x1, y1); (x2, y2); (x1 - dy, y1 + dx); (x2 - dy, y2 + dx) ]
            :: bcc
          else bcc)
        acc l)
    [] l
  |> List.map (List.sort_uniq compare)
  |> List.filter (fun l -> List.length l = 4)
  |> List.sort_uniq compare |> List.length

let _ =
  coords |> List.map (squares map) |> List.fold_left ( + ) 0 |> fun a ->
  a / 2 |> Printf.printf "%d\n"

let _ = coords |> List.flatten |> squares map |> Printf.printf "%d\n"
