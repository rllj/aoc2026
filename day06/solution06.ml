open Containers

let tbl = Hashtbl.create 1570

let input =
  In_channel.with_open_text "input06.txt" In_channel.input_lines
  |> List.concat_map (fun s ->
      s
      |> String.map (fun c -> if Char.equal c '-' then ',' else c)
      |> String.split_on_char ','
      |> List.filter_map int_of_string_opt
      |> function
      | hd :: tl -> List.map (fun x -> if x > hd then (x, hd) else (hd, x)) tl
      | [] -> assert false)
  |> List.sort_uniq ~cmp:Stdlib.compare
;;

List.iter
  (fun (k, v) ->
    let update k v =
      match Hashtbl.find_opt tbl k with
      | None -> Hashtbl.replace tbl k [ v ]
      | Some vs -> Hashtbl.replace tbl k (v :: vs)
    in
    update k v;
    update v k)
  input
;;

let corners =
  tbl |> Hashtbl.to_list
  |> List.sort (fun (_, a) (_, b) ->
      Int.compare (List.length a) (List.length b))
  |> List.take 4 |> List.map fst

let bfs start =
  let dist = Hashtbl.create 4096 in
  Hashtbl.replace dist start 0;
  let q = Queue.create () in
  Queue.push start q;
  while not (Queue.is_empty q) do
    let p = Queue.pop q in
    let d = Hashtbl.find dist p in
    List.iter
      (fun n ->
        if not (Hashtbl.mem dist n) then begin
          Hashtbl.replace dist n (d + 1);
          Queue.push n q
        end)
      (Hashtbl.find tbl p)
  done;
  dist

let () =
  match List.map bfs corners with
  | [] -> assert false
  | d0 :: _ as ds ->
      Hashtbl.iter
        (fun p d ->
          if List.for_all (fun t -> Hashtbl.find t p = d) ds then
            Printf.printf "%i\n" p)
        d0
