open Containers

let input =
  In_channel.with_open_text "input05.txt" In_channel.input_lines
  |> List.concat_map (String.split_on_char ' ')

let parse str =
  let s =
    String.to_list str
    |> List.group_succ ~eq:(fun a b ->
        Bool.equal (Char.is_digit_ascii a) (Char.is_digit_ascii b))
    |> List.map String.of_list
  in
  match s with
  | [ "[*"; n; "]" ] -> ( * ) (int_of_string n)
  | [ "[/"; n; "]" ] -> fun sum -> sum / int_of_string n
  | [ "[bksp]" ] -> fun sum -> sum / 10
  | [ "[oct]" ] -> fun sum -> Printf.sprintf "%o" sum |> int_of_string
  | [ "["; n; "]" ] -> fun sum -> (sum * 10) + int_of_string n
  | [ "["; lhs; "->"; rhs; "]" ] ->
      fun sum ->
        String.replace ~sub:lhs ~by:rhs (string_of_int sum) |> int_of_string
  | _ -> failwith (Printf.sprintf "failed to parse operation: '%s'" str)
;;

let ops = input |> List.map parse in
let tree max_depth =
  let tbl = Hashtbl.create 300 in
  let rec tree' n d =
    if d <> 0 then
      List.iter
        (fun op ->
          let res = op n in
          let d' = d - 1 in
          let shallower =
            match Hashtbl.find_opt tbl res with
            | None -> true
            | Some prev -> max_depth > 0 && d' > prev
          in
          if res < 10000 && shallower then (
            Hashtbl.replace tbl res d';
            tree' res d'))
        ops
  in
  tree' 0 max_depth;
  tbl
in

tree 3 |> Hashtbl.keys_list |> List.fold_left ( + ) 0
|> Printf.printf "Part one: %i\n";
tree (-1) |> Hashtbl.keys_list |> List.fold_left ( + ) 0
|> Printf.printf "Part two: %i\n"
