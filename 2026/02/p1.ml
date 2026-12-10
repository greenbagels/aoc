module CharMap = Map.Make (Char)

let table =
  String.to_seqi "roygbv" |> Seq.map (fun (x, y) -> (y, x)) |> CharMap.of_seq

let () =
  let ic = open_in "input" in
  let instructions = input_line ic in
  String.fold_left
    (fun (n, prev_ch) ch ->
      let j = CharMap.find ch table and k = CharMap.find prev_ch table in
      if j > k then (n + j - k, ch) else (n + j + 6 - k, ch))
    (0, 'r') instructions
  |> fun (n, _) -> print_int n
