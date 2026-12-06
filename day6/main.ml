let read_lines path = In_channel.with_open_text path In_channel.input_lines

module StrMap = Map.Make (String)

module PairSet = Set.Make (struct
  type t = int * int

  let compare = compare
end)

let map =
  read_lines "input"
  |> List.fold_left
       (fun map s ->
         let k, v = s |> String.split_first ~sep:"-" |> Option.get in
         v |> String.split_on_char ','
         |> List.fold_left
              (fun acc e ->
                acc |> StrMap.add_to_list k e |> StrMap.add_to_list e k)
              map)
       StrMap.empty

let rec shortest_path_rec seen t queue =
  if List.mem t queue then seen
  else
    let seen, queue =
      List.fold_left
        (fun (s, q) e ->
          List.fold_left
            (fun (ss, qq) ee ->
              if StrMap.mem ee ss then (ss, qq)
              else (StrMap.add ee e ss, ee :: qq))
            (s, q) (StrMap.find e map))
        (seen, []) queue
    in
    shortest_path_rec seen t queue

let rec create_path f t path seen =
  if f = t then path
  else
    let t = StrMap.find t seen in
    create_path f t (t :: path) seen

let shortest_path t f =
  shortest_path_rec StrMap.empty t [ f ] |> create_path f t [ t ]

let corners =
  map |> StrMap.to_list
  |> List.filter (fun (_, v) -> List.length v = 2)
  |> List.map fst

let pairs =
  corners |> List.to_seq
  |> Seq.product (List.to_seq corners)
  |> Seq.filter (fun (a, b) -> a < b)
  |> List.of_seq

let paths =
  pairs
  |> List.map (fun (a, b) -> shortest_path a b)
  |> List.sort List.compare_lengths

let edges =
  paths |> List.filter (fun l -> List.length l = List.length (List.hd paths))

let e1 = List.hd edges

let e2 =
  edges
  |> List.filter (fun e ->
      List.hd e <> List.hd e1
      && List.hd e <> (e1 |> List.rev |> List.hd)
      && List.hd e1 <> (e |> List.rev |> List.hd)
      && e |> List.rev |> List.hd <> (e1 |> List.rev |> List.hd))
  |> List.hd

let mid l = l |> List.drop (List.length l / 2) |> List.hd
let () = shortest_path (mid e1) (mid e2) |> mid |> print_endline

let circle coord a b =
  let n = List.length (shortest_path a b) in
  let l = List.init n Fun.id in
  let nl = List.map Int.neg l in
  List.combine (List.rev nl @ l) (nl @ List.rev l)
  @ List.combine (List.rev nl @ l) (l @ List.rev nl)
  |> List.map (fun (x, y) -> (fst coord + x, snd coord + y))
  |> PairSet.of_list

let possible_coords p =
  PairSet.inter (circle (47, 30) "1" p) (circle (29, 59) "2" p)
  |> PairSet.inter (circle (56, 35) "3" p)
  |> PairSet.inter (circle (42, 28) "10" p)
  |> PairSet.to_list

let extra =
  map |> StrMap.to_seq
  |> Seq.map (fun (k, _) -> (k, possible_coords k))
  |> Seq.find_map (fun (k, c) ->
      if List.length c = 1 then Some (k, List.hd c) else None)
  |> Option.get

let _ =
  possible_coords "2026" |> PairSet.of_list
  |> PairSet.inter (circle (snd extra) (fst extra) "2026")
  |> PairSet.choose
  |> fun (a, b) -> Printf.printf "%d,%d\n" a b
