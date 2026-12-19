
type value =
  | Abs of string * (int * int)
  | Rel of string * ((int * int) * string)
  | Mid of string * (string * string)

type expr = value list
