module IntMap = Map.Make (Int)

let () =
  let ic = open_in "input" in
  In_channel.input_lines ic |> List.map int_of_string
  |> List.fold_left
       (fun acc_map x ->
         IntMap.update x
           (fun y -> match y with None -> Some 1 | Some x -> Some (x + 1))
           acc_map)
       IntMap.empty
  |> IntMap.to_list
  |> List.sort (fun (k1, v1) (k2, v2) -> compare v1 v2)
  |> fun x ->
  match x with
  | (k1, v1) :: (k2, v2) :: (k3, v3) :: _ -> print_int (k1 * k2 * k3)
  | _ -> failwith "Invalid list size"
