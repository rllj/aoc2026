open Containers
open Containers.Fun

let sorted =
  In_channel.with_open_text "input01.txt" In_channel.input_lines
  |> List.map int_of_string |> List.group_by
  |> List.map (fun l -> (List.hd l, List.length l))
  |> List.sort (fun (_, l1) (_, l2) -> Int.compare l2 l1)
  |> List.map fst

let () =
  sorted |> List.take 3 |> List.fold_left ( * ) 1
  |> Printf.printf "Part 1: %i\n";
  sorted |> List.last 3 |> List.fold_left ( * ) 1
  |> Printf.printf "Part 2: %i\n"
