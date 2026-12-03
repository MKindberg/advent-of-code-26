let read_lines path = In_channel.with_open_text path In_channel.input_lines
let input = read_lines "input"

(* 5 *)
(* let input = "#.###\n.##.#\n##.##\n.#.#.\n.##.#" |> String.split_on_char '\n' *)

(* 1 *)
(* let input = "#...#\n.....\n.....\n.....\n#...#" |> String.split_on_char '\n' *)
(* let input = ".#...\n....#\n.....\n#....\n...#." |> String.split_on_char '\n' *)

(* let input = "..#..\n.....\n#...#\n.....\n..#.." |> String.split_on_char '\n' *)
(* let input = *)
(*   "....#..\n.......\n#......\n.......\n......#\n.......\n..#...." *)
(*   |> String.split_on_char '\n' *)

(* 6 *)
(* let input = *)
(*   "#..#..#\n.......\n.......\n#..#..#\n.......\n.......\n#..#..#" *)
(*   |> String.split_on_char '\n' *)

(* let input = *)
(*   "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.." *)
(*   |> String.split_on_char '\n' *)

(* 196 *)
(* let input = *)
(*   "#######\n#######\n#######\n#######\n#######\n#######\n#######" *)
(* |> String.split_on_char '\n' *)

let string_to_chars s = s |> String.to_seq |> List.of_seq
let map = input |> List.map string_to_chars
let enumerate l = List.mapi (fun i e -> (i, e)) l

let to_coord e (row, acc) =
  match e with
  | col, '.' -> (row, acc)
  | col, '#' -> (row, (col, row) :: acc)
  | _ -> failwith "Invalid char"

let coords =
  map
  |> List.map (fun l -> enumerate l)
  |> enumerate
  |> List.map (fun (r, l) -> List.fold_right to_coord l (r, []))
  |> List.map (fun (r, l) -> l)

let has_coord m (x, y) =
  if y >= 0 && x >= 0 && y < List.length m && x < (List.hd m |> List.length)
  then List.nth m y |> (Fun.flip List.nth) x |> Char.equal '#'
  else false

let squares map l =
  l |> List.to_seq
  |> Seq.product (List.to_seq l)
  |> Seq.filter (fun (a, b) -> a <> b)
  |> List.of_seq
  |> List.filter_map (fun ((x1, y1), (x2, y2)) ->
      let dx = x2 - x1 and dy = y2 - y1 in
      if has_coord map (x1 - dy, y1 + dx) && has_coord map (x2 - dy, y2 + dx)
      then Some [ (x1, y1); (x2, y2); (x1 - dy, y1 + dx); (x2 - dy, y2 + dx) ]
      else None)
  |> List.map (List.sort_uniq compare)
  |> List.filter (fun l -> List.length l = 4)
  |> List.sort_uniq compare |> List.length

let _ =
  coords |> List.map (squares map) |> List.fold_left ( + ) 0 |> fun a ->
  a / 2 |> Printf.printf "%d\n"

let _ = coords |> List.flatten |> squares map |> Printf.printf "%d\n"
