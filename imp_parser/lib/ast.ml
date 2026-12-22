type aexpr =
  | Number of int
  | Var of string
  | Add of aexpr * aexpr
  | Sub of aexpr * aexpr
  | Mul of aexpr * aexpr

type bexpr =
  | True
  | False
  | Eq of aexpr * aexpr
  | Ne of aexpr * aexpr
  | Le of aexpr * aexpr
  | Gt of aexpr * aexpr
  | Not of bexpr
  | And of bexpr * bexpr

type stmt =
  | Skip
  | Assign of string * aexpr 
  | Sequence of stmt * stmt
  | If of bexpr * stmt * stmt
  | While of bexpr * stmt
