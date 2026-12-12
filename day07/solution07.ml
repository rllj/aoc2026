module SMap = Map.Make (String)

type eq = float SMap.t * (float * float)

let pair s =
  String.split_on_char ',' s |> List.map float_of_string |> function
  | [ a; b ] -> (a, b)
  | _ -> failwith "malformed pair"

let parse line =
  match String.split_on_char ' ' line with
  | [ name; "is"; "at"; p ] -> (SMap.of_list [ (name, 1.0) ], pair p)
  | [ name; "is"; "between"; a; "and"; b ] ->
      (SMap.of_list [ (name, 2.0); (a, -1.0); (b, -1.0) ], (0., 0.))
  | [ name; "is"; p; "from"; src ] ->
      (SMap.of_list [ (name, 1.0); (src, -1.0) ], pair p)
  | _ -> failwith "malformed line"

let ( / ) (x, y) d = (x /. d, y /. d)
let ( * ) (x, y) d = (x *. d, y *. d)
let add_pairs (x, y) (x', y') = (x +. x', y +. y')
let scale (eq, c) s : eq = (SMap.map (fun v -> v *. s) eq, c * s)

let add_eqs (lvars, lc) (rvars, rc) =
  ( SMap.union
      (fun _ v1 v2 -> if v1 +. v2 = 0. then None else Some (v1 +. v2))
      lvars rvars,
    add_pairs lc rc )

let rec solve solved eqs =
  match eqs with
  | (row, c) :: rest ->
      let row = SMap.filter (fun _ v -> v <> 0.) row in
      if SMap.is_empty row then solve solved rest
      else
        let pivot, coeff = SMap.min_binding row in
        let scaled = (SMap.map (fun v -> v /. coeff) row, c / coeff) in
        List.map
          (fun ((vars, _) as eq) ->
            match SMap.find_opt pivot vars with
            | Some v ->
                let elim = scale scaled (-.v) in
                add_eqs eq elim
            | None -> eq)
          rest
        |> solve (scaled :: solved)
  | [] -> solved

let back_subst eqs =
  List.fold_left
    (fun acc (vars, (cx, cy)) ->
      let pivot, _ = SMap.min_binding vars in
      let v =
        SMap.fold
          (fun k coeff (x, y) ->
            if k = pivot then (x, y)
            else
              match SMap.find_opt k acc with
              | Some (vx, vy) -> (x -. (coeff *. vx), y -. (coeff *. vy))
              | None -> (x, y))
          vars (cx, cy)
      in
      SMap.add pivot v acc)
    SMap.empty eqs

let () =
  let vals =
    In_channel.with_open_text "input07.txt" In_channel.input_lines
    |> List.map parse |> solve [] |> back_subst
  in
  let x1, y1 = SMap.find "SHOVEL" vals in
  let x2, y2 = SMap.find "X" vals in
  Printf.printf "Part 1: %g,%g\n" x1 y1;
  Printf.printf "Part 2: %g,%g\n" x2 y2
