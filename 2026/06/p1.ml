module IntMap = Map.Make (Int)

let generate_lattice lines =
  let parse_line line =
    match String.split_on_char '-' line with
    | [ f; l ] -> f :: String.split_on_char ',' l |> List.map int_of_string
    | _ -> failwith "err"
  in
  let half_parsed = List.map parse_line lines in
  let lattice =
    List.fold_left
      (fun m l ->
        match l with
        | [] -> failwith "err"
        | h :: t ->
            let add_non_dupe x =
             (function
             | None -> Some [ x ]
             | Some xs -> (
                 match List.find_opt (( = ) x) xs with
                 | None -> Some (x :: xs)
                 | Some _ -> Some xs))
            in
            List.fold_left
              (fun acc x ->
                IntMap.update h (add_non_dupe x) acc
                |> IntMap.update x (add_non_dupe h))
              m t)
      IntMap.empty half_parsed
  in
  lattice

let find_shortest_path v1 v2 m =
  let rec aux path visited current_level next_level =
    let v = List.hd path in
    (*let () = Printf.printf "%d\n" v in*)
    if v = v2 then path
    else
      let unseen_neighbors =
        IntMap.find v m |> List.filter (fun x -> IntMap.find x visited == 0)
      in
      let new_visited =
        List.fold_left
          (fun acc x -> IntMap.add x 1 acc)
          visited unseen_neighbors
        |> IntMap.add v 1
      in
      let next = next_level @ List.map (fun x -> x :: path) unseen_neighbors in
      match current_level with
      | [] -> aux (List.hd next) new_visited (List.tl next) []
      | h :: t -> aux h new_visited t next
  in
  aux [ v1 ] (IntMap.map (fun _ -> 0) m) [] []

let () =
  let lattice = open_in "input" |> In_channel.input_lines |> generate_lattice in
  match
    IntMap.filter (fun _ v -> List.length v == 2) lattice
    |> IntMap.bindings
    |> List.map (fun (k, _) -> k)
  with
  | p :: t ->
      let paths =
        List.map (fun x -> (x, find_shortest_path p x lattice)) t
        |> List.sort (fun (_, x) (_, y) ->
            compare (List.length x) (List.length y))
      in
      let _, path_pq = List.nth paths 0 in
      let m, _ = List.nth paths 1 in
      let n, _ = List.nth paths 2 in
      let path_mn = find_shortest_path m n lattice in
      let midpoint l = (List.length l - 1) / 2 |> List.nth l in
      find_shortest_path (midpoint path_pq) (midpoint path_mn) lattice
      |> midpoint |> print_int
  | _ -> failwith "err"
