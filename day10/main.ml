let read_lines path = In_channel.with_open_text path In_channel.input_lines

module CoordMap = Map.Make (struct
  type t = int * int

  let compare = compare
end)

let parse_region region =
  region
  |> List.map (fun s -> s |> String.to_seq |> List.of_seq)
  |> List.mapi (fun y l -> l |> List.mapi (fun x e -> ((x, y), e)))
  |> List.flatten |> CoordMap.of_list

let regions =
  read_lines "input"
  |> List.fold_left (fun acc s -> s ^ "\n" ^ acc) ""
  |> String.split_all ~sep:"\n\n"
  |> List.map (String.split_on_char '\n')
  |> List.map parse_region

let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

let rec solve_robot map visited start =
  if CoordMap.find start map = 'S' then Some (List.length visited)
  else
    [ (1, 0); (-1, 0); (0, 1); (0, -1) ]
    |> List.map (add start)
    |> List.filter (fun c ->
        CoordMap.find c map = '.' || CoordMap.find c map = 'S')
    |> List.filter (fun c -> Bool.not (List.exists (( = ) c) visited))
    |> List.filter_map (fun c -> solve_robot map (c :: visited) c)
    |> List.sort compare |> Fun.flip List.nth_opt 0

let solve_region region =
  region
  |> CoordMap.filter (fun _ v -> v = '@')
  |> CoordMap.to_list |> List.map fst
  |> List.map (solve_robot region [])
  |> List.map Option.get |> List.fold_left ( + ) 0

let _ = regions |> List.map solve_region |> List.fold_left Int.mul 1
