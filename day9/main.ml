let read_lines path = In_channel.with_open_text path In_channel.input_lines

type direction = Up | Down | Left | Right

module CoordMap = Map.Make (struct
  type t = int * int

  let compare = compare
end)

let board =
  read_lines "input" |> List.map (fun s -> s |> String.to_seq |> List.of_seq)

let coords =
  board
  |> List.mapi (fun y row -> row |> List.mapi (fun x e -> ((x, y), e)))
  |> List.flatten |> CoordMap.of_list

let connection (dir, e) =
  if e = None then false
  else
    let e = Option.get e in
    match dir with
    | Up -> e = 'F' || e = '7' || e = '|'
    | Down -> e = 'L' || e = '|' || e = 'J'
    | Left -> e = 'L' || e = '-' || e = 'F'
    | Right -> e = '7' || e = '-' || e = 'J'

let no_connection (dir, e) =
  if e = Some '.' then false else Bool.not (connection (dir, e))

let repair coords x y e =
  if e <> '.' then e
  else
    let right = (Right, CoordMap.find_opt (x + 1, y) coords) in
    let left = (Left, CoordMap.find_opt (x - 1, y) coords) in
    let up = (Up, CoordMap.find_opt (x, y - 1) coords) in
    let down = (Down, CoordMap.find_opt (x, y + 1) coords) in
    match () with
    | _
      when (connection up && connection down)
           || (no_connection left && no_connection right) ->
        '|'
    | _
      when (connection left && connection right)
           || (no_connection up && no_connection down) ->
        '-'
    | _
      when (connection up && connection left)
           || (no_connection down && no_connection right) ->
        'J'
    | _
      when (connection up && connection right)
           || (no_connection down && no_connection left) ->
        'L'
    | _
      when (connection down && connection left)
           || (no_connection up && no_connection right) ->
        '7'
    | _
      when (connection down && connection right)
           || (no_connection up && no_connection left) ->
        'F'
    | _ -> e

let rec fix coords =
  let c = CoordMap.mapi (fun (x, y) e -> repair coords x y e) coords in
  if c = coords then c else fix c

let coords = fix coords

let price = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let cost =
  CoordMap.mapi (fun (x, y) e -> (1 + y + (x * 1000)) * price e) coords
  |> CoordMap.to_list |> List.map snd |> List.fold_left ( + ) 0
