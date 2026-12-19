{
open Parser
}

let white = [' ' '\t']+
let digit = ['0'-'9']
let int = ['+' '-']? digit+
let letter = ['A'-'Z']
let id = letter+

rule read =
  parse
  | white { read lexbuf }
  | "is between" { ISBETWEEN }
  | "is at" { ISAT }
  | "is" { IS }
  | "from" { FROM }
  | "and" { AND }
  | "," { COMMA }
  | "\n" { NEWLINE }
  | id { ID (Lexing.lexeme lexbuf) }
  | int { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | eof { EOF }
  | _ as c { failwith (Printf.sprintf "unexpected character: %C" c) }
