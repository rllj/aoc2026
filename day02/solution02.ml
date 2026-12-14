open Containers

let p_of_c a =
  match a with
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | _ -> failwith (String.make 1 a)

let input =
  In_channel.with_open_text "input02.txt" In_channel.input_line
  |> Option.get |> String.to_list |> List.map p_of_c

let rec solve p l =
  match l with x :: xs -> solve (p + Int.rem (x - p - 1) 6 + 1) xs | [] -> p

let () =
  solve 0 input |> Printf.printf "%i\n";
  input
  |> List.sort (fun x y -> Int.compare ((6 - x) mod 6) ((6 - y) mod 6))
  |> solve 0 |> Printf.printf "%i\n"
