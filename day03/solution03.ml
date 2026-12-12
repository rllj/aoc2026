open Containers

let input =
  In_channel.with_open_text "input03.txt" In_channel.input_lines
  |> List.mapi (fun y a ->
      a |> String.to_seqi
      |> Seq.filter_map (fun (x, c) ->
          if Char.equal c '#' then Some (x, y) else None)
      |> List.of_seq)
  |> List.concat

let tbl = input |> List.map (fun x -> (x, ())) |> Hashtbl.of_list

let exists_square (ax, ay) (bx, by) =
  let dx = bx - ax in
  let dy = by - ay in
  let c = (ax - dy, ay + dx) in
  let d = (bx - dy, by + dx) in
  bx > ax && by >= ay && Hashtbl.mem tbl c && Hashtbl.mem tbl d

let solve ps =
  List.fold_left
    (fun (cnt1, cnt2) (ax, ay) ->
      List.fold_left
        (fun (c1, c2) (bx, by) ->
          if exists_square (ax, ay) (bx, by) then
            ((if ay = by then c1 + 1 else c1), c2 + 1)
          else (c1, c2))
        (cnt1, cnt2) ps)
    (0, 0) ps

let () =
  let sol1, sol2 = solve input in
  Printf.printf "Part 1: %i\n" sol1;
  Printf.printf "Part 2: %i\n" sol2
