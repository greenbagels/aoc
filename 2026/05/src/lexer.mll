{
open Parser
}

let white = [' ' '\t' '\n']+
let digit = ['0'-'9']
let int = digit+

rule read =
  parse
  | white { read lexbuf }
  | "[" { LBRACKET }
  | "]" { RBRACKET }
  | "->" { ARROW }
  | "*" { TIMES }
  | "/" { DIV }
  | "bksp" { BKSP }
  | "oct" { OCT }
  | int { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | eof { EOF}
  | _ as c { failwith (Printf.sprintf "unexpected character: %C" c) }
