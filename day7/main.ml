let read_lines path = In_channel.with_open_text path In_channel.input_lines

module StrMap = Map.Make (String)

type parsed =
  | Equal of int * int
  | Add of (int * int) * string
  | Avg of string * string

type row = Parsed of parsed | Unparsed of string

let equations =
  read_lines "input"
  |> List.map (fun s -> s |> String.split_first ~sep:" " |> Option.get)
  |> List.map (fun (a, b) -> (a, Unparsed b))
  |> StrMap.of_list

let parsers =
  [
    (fun s -> Scanf.sscanf_opt s "is at %d,%d%!" (fun a b -> Equal (a, b)));
    (fun s ->
      Scanf.sscanf_opt s "is %d,%d from %s%!" (fun a b c -> Add ((a, b), c)));
    (fun s ->
      Scanf.sscanf_opt s "is between %s and %s%!" (fun a b -> Avg (a, b)));
  ]

let parse s = parsers |> List.find_map (fun f -> f s) |> Option.get

let rec get = function
  | Equal (x, y) -> (x, y)
  | Add ((x, y), s) ->
      let c = find s in
      (fst c + x, snd c + y)
  | Avg (a, b) ->
      let c = find a and d = find b in
      ((fst c + fst d) / 2, (snd c + snd d) / 2)

and find s =
  let e = equations |> StrMap.find s in
  match e with Parsed p -> p |> get | Unparsed s -> parse s |> get

let _ = find "SHOVEL"
