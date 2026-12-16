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
  let corners =
    IntMap.filter (fun _ v -> List.length v == 2) lattice
    |> IntMap.bindings
    |> List.map (fun (k, _) -> k)
  in
  let isqrt x =
    let rec aux k x = if k * k >= x then k else aux (k + 1) x in
    aux 0 x
  in
  (* use the taxicab metric to determine corner orientation *)
  let l1_dist x y = List.length (find_shortest_path x y lattice) - 1 in
  let dim = isqrt (IntMap.bindings lattice |> List.length) in
  let bot_l =
    List.find (fun x -> l1_dist x 3 == l1_dist x 1 + l1_dist 1 3) corners
  in
  let top_l =
    List.find (fun x -> l1_dist x 3 == l1_dist x 2 + l1_dist 2 3) corners
  in
  let bot_r =
    List.find (fun x -> l1_dist x 2 == l1_dist x 1 + l1_dist 1 2) corners
  in
  let top_r =
    List.find (fun x -> l1_dist x 1 == l1_dist x 3 + l1_dist 1 3) corners
  in
  Printf.printf "dim: %d\n" dim;
  Printf.printf "%d %d\n%d %d\n" top_l top_r bot_l bot_r;
  List.iter
    (fun x -> Printf.printf "%d " (l1_dist x 2026))
    [ bot_l; top_l; bot_r; top_r ];
  print_newline ();
  List.iter
    (fun x -> Printf.printf "%d " (l1_dist x 1))
    [ bot_l; top_l; bot_r; top_r ];
  print_newline ()
(* now just solve the linear system yourself *)
