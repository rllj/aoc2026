open Containers
open Containers.Fun

let seed, start, length =
  In_channel.with_open_text "input08.txt" In_channel.input_lines
  |> List.map (String.rtake_while (not % Char.is_whitespace_ascii))
  |> function
  | [ seed; start; length ] -> (seed, int_of_string start, int_of_string length)
  | _ -> failwith "malformed input"

let triangle_num n = n * (n + 1) / 2

let triangle_gte t =
  let tf = float_of_int t in
  let n = (sqrt ((8. *. tf) +. 1.) -. 1.) /. 2. |> ceil |> int_of_float in
  (n, triangle_num n)

let s_len = String.length seed

let rec solve seed pos =
  if pos <= s_len then seed.[pos - 1]
  else
    let offset_pos = pos - s_len in
    let next_triangle_idx, next_triangle_val = triangle_gte offset_pos in
    let diff = next_triangle_val - offset_pos in
    solve seed (next_triangle_idx + diff)

let () =
  List.init length (fun i -> solve seed (start + i))
  |> String.of_list
  |> Printf.printf "Part one: %s\n";
  List.init length (fun i -> solve seed (start + i + 100_000_000_000_000))
  |> String.of_list
  |> Printf.printf "Part two: %s\n"
