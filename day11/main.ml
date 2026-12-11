let read_lines path = In_channel.with_open_text path In_channel.input_lines

type operators =
  | Add of int
  | Sub of int
  | AddIfGt of int * int
  | AddIfLt of int * int
  | SubIfGt of int * int
  | SubIfLt of int * int

let parsers =
  [
    (fun s -> Scanf.sscanf_opt s "acc = acc + %d%!" (fun a -> Add a));
    (fun s -> Scanf.sscanf_opt s "acc = %d - acc%!" (fun a -> Sub a));
    (fun s -> Scanf.sscanf_opt s "acc = acc + %d if acc > %d%!" (fun a b -> AddIfGt (a, b)));
    (fun s -> Scanf.sscanf_opt s "acc = acc + %d if acc < %d%!" (fun a b -> AddIfLt (a, b)));
    (fun s -> Scanf.sscanf_opt s "acc = %d - acc if acc > %d%!" (fun a b -> SubIfGt (a, b)));
    (fun s -> Scanf.sscanf_opt s "acc = %d - acc if acc < %d%!" (fun a b -> SubIfLt (a, b)));
  ] [@@ocamlformat "disable"]

let parse s = parsers |> List.find_map (fun f -> f s) |> Option.get

let apply acc = function
  | Add x -> acc + x
  | Sub x -> x - acc
  | AddIfGt (x, y) when acc > y -> acc + x
  | AddIfLt (x, y) when acc < y -> acc + x
  | SubIfGt (x, y) when acc > y -> x - acc
  | SubIfLt (x, y) when acc < y -> x - acc
  | _ -> acc

let ops = read_lines "input" |> List.map parse |> List.fold_left apply 2026
