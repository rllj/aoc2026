let input =
  In_channel.with_open_text "input02.txt" In_channel.input_line
  |> Option.get |> String.to_seq |> List.of_seq
in

let p_of_c a =
  match a with
  | 'r' -> 6
  | 'o' -> 7
  | 'y' -> 8
  | 'g' -> 9
  | 'b' -> 10
  | 'v' -> 11
  | _ -> failwith (String.make 1 a)
in

let rec solve1 l p =
  match l with
  | x :: xs -> solve1 xs (p + ((((p_of_c x - (p mod 6)) mod 6) + 5) mod 6) + 1)
  | [] -> p
in

solve1 input 0 |> Printf.printf "%i\n";

let p_of_c2 a =
  match a with
  | 'r' -> 0
  | 'o' -> 5
  | 'y' -> 4
  | 'g' -> 3
  | 'b' -> 2
  | 'v' -> 1
  | _ -> failwith (String.make 1 a)
in

let a =
  input
  |> List.map (fun x -> (x, p_of_c2 x))
  |> List.sort (fun (_, x) (_, y) -> Int.compare x y)
  |> List.map (fun (x, _) -> x)
in
solve1 a 0 |> Printf.printf "%i\n"
