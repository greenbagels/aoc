type rule =
  | Append of int
  | Mult of int
  | Div of int
  | Replace of string * string
  | Oct
  | Bksp

type expr = rule list
