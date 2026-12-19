
open Ast

let parse (s : string) : expr =
  let ic = open_in s in
  let lexbuf = Lexing.from_channel ic in
  let ast = Parser.prog Lexer.read lexbuf in
  ast

let (++) (a, b) (c,d) = (a+c, b+d)

let (//) (a, b) n = (a/n, b/n)

let reduce_tree l =
  let f tgt_id = (fun x -> match x with | Rel (id, _) | Mid (id, _) | Abs (id, _) -> id = tgt_id) in
  let rec aux l id =
    match List.find (f id) l with
    | Mid (_, (id_b, id_c)) ->
        ((aux l id_b) ++ (aux l id_c)) // 2
    | Abs (_, coords) -> coords
    | Rel (_, ((dx, dy), id_b)) ->
        (aux l id_b) ++ (dx, dy)
  in aux l "SHOVEL"

let () = parse "input" |> reduce_tree |> (fun (x, y) -> Printf.printf "%d, %d\n" x y)
