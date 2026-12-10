
let () =
  let ic = open_in "input" in
  let grid = In_channel.input_lines ic |> List.map (fun x -> String.to_seq x |> Array.of_seq) |> Array.of_list in
  let n = ref 0 in
  let d = Array.length grid in
  for i = 0 to d - 2 do
    for j = 0 to d - 2 do
      if grid.(i).(j) != '#' then () else
      for y = 0 to d-1 do
        for x = 1 to d-1 do
          try
            if grid.(i).(j) = grid.(i+y).(j+x) && grid.(i+x).(j-y) = grid.(i).(j) && grid.(i+y).(j+x) = grid.(i+y+x).(j+x-y) then n := !n + 1 else ()
          with _ -> ()
        done
      done
    done
  done;
  print_int !n
