open Containers
open Containers.Fun

let parse_cond s acc =
  match s with
  | [ "if"; "acc"; ">"; n ] -> acc > int_of_string n
  | [ "if"; "acc"; "<"; n ] -> acc < int_of_string n
  | [] -> true
  | _ -> failwith "invalid conditional"

let parse str =
  let s = String.split_on_char ' ' str in
  match s with
  | "acc" :: "=" :: "acc" :: "+" :: addend :: rest ->
      let a = int_of_string addend in
      let cond = parse_cond rest in
      fun acc -> if cond acc then acc + a else acc
  | "acc" :: "=" :: minuend :: "-" :: "acc" :: rest ->
      let a = int_of_string minuend in
      let cond = parse_cond rest in
      fun acc -> if cond acc then a - acc else acc
  | _ -> failwith (Printf.sprintf "invalid line: '%s'" str)

let non_empty (lo, hi) = lo < hi

let split_gt (lo, hi) split =
  let low, high = ((lo, min hi (split + 1)), (max lo (split + 1), hi)) in
  (List.filter non_empty [ low ], List.filter non_empty [ high ])

let split_lt (lo, hi) split =
  let low, high = ((lo, min hi split), (max lo split, hi)) in
  (List.filter non_empty [ low ], List.filter non_empty [ high ])

let parse_inv str =
  let s = String.split_on_char ' ' str in
  let inv, rest =
    match s with
    | "acc" :: "=" :: "acc" :: "+" :: addend :: rest ->
        ((fun acc -> acc - int_of_string addend), rest)
    | "acc" :: "=" :: minuend :: "-" :: "acc" :: rest ->
        ((fun acc -> int_of_string minuend - acc), rest)
    | _ -> failwith "invalid operation"
  in
  let inv_range (lo, hi) =
    let a = inv lo and b = inv (hi - 1) in
    (min a b, max a b + 1)
  in
  match rest with
  | [ "if"; "acc"; cnd; cmp ] ->
      let cmp = int_of_string cmp in

      fun ranges ->
        if String.equal cnd "<" then
          List.flat_map
            (fun range ->
              let lt, _ = split_lt (inv_range range) cmp in
              let _, ge = split_lt range cmp in
              lt @ ge)
            ranges
        else if String.equal cnd ">" then
          List.flat_map
            (fun range ->
              let _, gt = split_gt (inv_range range) cmp in
              let le, _ = split_gt range cmp in
              gt @ le)
            ranges
        else failwith "invalid comparison op"
  | [] -> fun ranges -> List.map inv_range ranges
  | _ -> failwith (Printf.sprintf "invalid line: '%s'" str)

let range_sum (lo, hi) =
  let a = lo - 1 and b = hi - 1 in
  (b - a) * (a + b + 1) / 2

let () =
  let func =
    In_channel.with_open_text "input11.txt" In_channel.input_lines
    |> List.map parse
    |> List.fold_left (fun facc f -> f % facc) id
  in
  let func_inv =
    In_channel.with_open_text "input11.txt" In_channel.input_lines
    |> List.rev |> List.map parse_inv
    |> List.fold_left (fun facc f -> f % facc) id
  in

  Printf.printf "Part 1: %i\n" (func 2026);
  func_inv [ (2026, 2027) ]
  |> (fun ranges ->
  List.fold_right (fun range acc -> range_sum range + acc) ranges 0)
  |> Printf.printf "Part 2: %i\n"
