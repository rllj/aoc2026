open Containers
open Containers.Fun

type dir = Up | Down | Left | Right

let get_neighbours board (x, y) =
  [ ((1, 0), Right); ((0, 1), Down); ((-1, 0), Left); ((0, -1), Up) ]
  |> List.filter_map (fun ((offset_x, offset_y), dir) ->
      let xd = x + offset_x and yd = y + offset_y in
      match
        Option.bind (Array.get_safe board yd) (fun arr -> Array.get_safe arr xd)
      with
      | Some c -> Some (dir, c)
      | None -> None)

let input =
  In_channel.with_open_text "input09.txt" In_channel.input_lines
  |> List.map (String.to_list %> Array.of_list)
  |> Array.of_list

let has_pipe dir c =
  match (dir, c) with
  | Right, ('-' | '7' | 'J') -> true
  | Left, ('-' | 'F' | 'L') -> true
  | Up, ('|' | '7' | 'F') -> true
  | Down, ('|' | 'L' | 'J') -> true
  | _ -> false

let can_pass dir c = has_pipe dir c || Char.equal c '.'

let convolute board =
  let has_changed = ref false in
  let board =
    Array.mapi
      (fun y arr ->
        Array.mapi
          (fun x c ->
            if not (Char.equal c '.') then c
            else
              let neighbours = get_neighbours board (x, y) in
              let passable =
                neighbours
                |> List.filter_map (fun (d, c) ->
                    if can_pass d c then Some d else None)
              in
              let pipes =
                List.filter_map
                  (fun (d, c) -> if has_pipe d c then Some d else None)
                  neighbours
              in
              let dirs = if List.length pipes = 2 then pipes else passable in
              let new_c =
                match dirs with
                | [ Right; Left ] -> '-'
                | [ Right; Up ] -> 'L'
                | [ Right; Down ] -> 'F'
                | [ Down; Left ] -> '7'
                | [ Down; Up ] -> '|'
                | [ Left; Up ] -> 'J'
                | _ -> c
              in
              if not (Char.equal new_c c) then has_changed := true;
              new_c)
          arr)
      board
  in
  (board, !has_changed)

let rec solve board =
  let board, has_changed = convolute board in
  if not has_changed then board else solve board

let value = function
  | '|' -> 2
  | '-' -> 3
  | 'F' -> 5
  | '7' -> 7
  | 'L' -> 11
  | 'J' -> 13
  | _ -> 0

let () =
  let solved = solve input in
  Array.iter
    (fun row ->
      Array.iter (fun c -> Printf.printf "%c " c) row;
      print_endline "")
    solved;
  Array.mapi
    (fun y arr ->
      Array.mapi
        (fun x c ->
          let fac = (x * 1000) + y + 1 in
          value c * fac)
        arr)
    solved
  |> Array.fold_left
       (fun acc arr -> acc + Array.fold_left (fun acc c -> acc + c) 0 arr)
       0
  |> print_int;
  print_endline ""
