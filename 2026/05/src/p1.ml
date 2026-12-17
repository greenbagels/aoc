
(* To be completely overkill (and to motivate us to brush up on PLT, we are going to
   use Menhir (a parser/lexer generator) to define a context-free grammar representing
   any possible list of possible microwave buttons, and then generate a parser for it
   that produces a list of functions that transform integer inputs based on it.

  To start, we define a BNF for our microwave button language:

  <expr> ::= "[" <rule> "]" | <expr> "[" <rule> "]"

  <rule> ::= <int> | "*" <int> | "/" <int> | <int> "->" <int> | "oct" | "bksp"

  We OCaml-ify this in the other lexer/parser files. But now let's try it out. *)

open Ast

let parse (s : string) : expr =
  let ic = open_in s in
  let lexbuf = Lexing.from_channel ic in
  let ast = Parser.prog Lexer.read lexbuf in
  ast

let eval (e : expr) : (int -> int) list =
  let eval_rule (r : rule) : (int -> int) = match r with
    | Append y -> (fun x -> string_of_int x ^ string_of_int y |> int_of_string)
    | Mult y -> (fun x -> x * y)
    | Div y -> (fun x -> x / y)
    | Replace (y,z) -> (fun x -> string_of_int x |> String.replace_all ~sub:y ~by:z |> int_of_string)
    | Oct -> (fun x -> Printf.sprintf "%o" x |> int_of_string)
    | Bksp -> (fun x -> let y = string_of_int x |> String.drop_last 1 in
      if y = "" then 0 else int_of_string y)
  in List.map eval_rule e

let apply ops nums =
  List.map (fun (x : int) -> List.map (fun (y : int -> int) -> y x) ops) nums |> List.flatten

let () =
  let ops = parse "input" |> eval in
  let x1 = apply ops [0] in
  let x2 = apply ops x1 in
  let x3 = apply ops x2 in
  x1 @ x2 @ x3 |> List.sort_uniq compare |> List.fold_left (+) 0 |> print_int
