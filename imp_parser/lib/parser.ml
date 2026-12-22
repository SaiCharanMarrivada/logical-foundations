include Lexer
include Ast
module StringSet = Set.Make (String)

let ( let* ) = Result.bind

let keywords =
  StringSet.of_list
    [ "while"; "skip"; "do"; "end"; "if"; "then"; "else"; "true"; "false" ]

let expect s = function
  | [] -> Error (Printf.sprintf "Expected '%s', got EOF" s)
  | x :: xs ->
      if x = s then Ok ((), xs)
      else Error (Printf.sprintf "Expected '%s', got '%s'" s x)

let rec parse_aexpr precedence tokens =
  let* left, tokens = parse_atomic_aexpr tokens in
  let rec go left tokens =
    match tokens with
    | (("+" | "-") as op) :: rest ->
        if precedence >= 1 then Ok (left, tokens)
        else
          let* left, tokens = parse_sum_aexpr op left rest in
          go left tokens
    | "*" :: rest ->
        if precedence >= 2 then Ok (left, tokens)
        else
          let* left, tokens = parse_product_aexpr left rest in
          go left tokens
    | _ -> Ok (left, tokens)
  in
  go left tokens

and parse_product_aexpr left tokens =
  let* right, tokens = parse_aexpr 2 tokens in
  Ok (Mul (left, right), tokens)

and parse_atomic_aexpr tokens =
  match tokens with
  | x :: tokens when Lexer.is_alpha x.[0] ->
      if StringSet.mem x keywords then
        Error (Printf.sprintf "Keyword '%s' cannot be used as an identifier" x)
      else Ok (Var x, tokens)
  | x :: tokens when Lexer.is_digit x.[0] -> (
      match int_of_string_opt x with
      | Some n -> Ok (Number n, tokens)
      | None -> Error "Failed to parse the number")
  | "(" :: tokens ->
      let* a, tokens = parse_aexpr 0 tokens in
      let* (), tokens = expect ")" tokens in
      Ok (a, tokens)
  | _ -> Error "Expected primary arithmetic expression"

and parse_sum_aexpr op left tokens =
  let* right, tokens = parse_aexpr 1 tokens in
  if op = "+" then Ok (Add (left, right), tokens)
  else Ok (Sub (left, right), tokens)

let rec parse_bexpr tokens = parse_conjunction tokens

and parse_comparison tokens =
  let* left, tokens = parse_aexpr 0 tokens in
  match tokens with
  | "=" :: tokens ->
      let* right, tokens = parse_aexpr 0 tokens in
      Ok (Eq (left, right), tokens)
  | "<>" :: tokens ->
      let* right, tokens = parse_aexpr 0 tokens in
      Ok (Ne (left, right), tokens)
  | "<=" :: tokens ->
      let* right, tokens = parse_aexpr 0 tokens in
      Ok (Le (left, right), tokens)
  | ">" :: tokens ->
      let* right, tokens = parse_aexpr 0 tokens in
      Ok (Gt (left, right), tokens)
  | _ -> Error "Expected one of '=', '<>', '<=', '>'"

and parse_atomic_bexpr = function
  | "true" :: tokens -> Ok (True, tokens)
  | "false" :: tokens -> Ok (False, tokens)
  | "(" :: tokens as tokens' -> (
      match parse_bexpr tokens with
      | Ok (b, tokens) ->
          let* _, tokens = expect ")" tokens in
          Ok (b, tokens)
      | _ -> parse_comparison tokens')
  | tokens -> parse_comparison tokens

and parse_negation = function
  | "~" :: tokens ->
      let* b, tokens = parse_negation tokens in
      Ok (Not b, tokens)
  | tokens -> parse_atomic_bexpr tokens

and parse_conjunction tokens =
  let* first, tokens = parse_negation tokens in
  let rec loop result = function
    | "&&" :: tokens ->
        let* next, tokens = parse_negation tokens in
        loop (And (result, next)) tokens
    | tokens -> Ok (result, tokens)
  in
  loop first tokens

let rec parse_stmt tokens =
  let* s1, tokens =
    match tokens with
    | "skip" :: tokens -> Ok (Skip, tokens)
    | "if" :: tokens -> parse_if tokens
    | "while" :: tokens -> parse_while tokens
    | _ -> parse_assignment tokens
  in
  match tokens with
  | ";" :: tokens ->
      let* s2, tokens = parse_stmt tokens in
      Ok (Sequence (s1, s2), tokens)
  | _ -> Ok (s1, tokens)

and parse_assignment tokens =
  match tokens with
  | x :: tokens when Lexer.is_alpha x.[0] ->
      if StringSet.mem x keywords then
        Error (Printf.sprintf "Keyword '%s' cannot be used as an identifier" x)
      else
        let* (), tokens = expect ":=" tokens in
        let* a, tokens = parse_aexpr 0 tokens in
        Ok (Assign (x, a), tokens)
  | x :: _ -> Error (Printf.sprintf "Expected identifier, got '%s'" x)
  | [] -> Error "Expected identifier, got EOF"

and parse_if tokens =
  let* guard, tokens = parse_bexpr tokens in
  let* (), tokens = expect "then" tokens in
  let* then_, tokens = parse_stmt tokens in
  let* (), tokens = expect "else" tokens in
  let* else_, tokens = parse_stmt tokens in
  let* (), tokens = expect "end" tokens in
  Ok (If (guard, then_, else_), tokens)

and parse_while tokens =
  let* condition, tokens = parse_bexpr tokens in
  let* (), tokens = expect "do" tokens in
  let* body, tokens = parse_stmt tokens in
  let* (), tokens = expect "end" tokens in
  Ok (While (condition, body), tokens)

let parse s =
  let* tokens = tokenize s in
  let* s, tokens = parse_stmt tokens in
  match tokens with
  | x :: _ -> Error (Printf.sprintf "Expected EOF, got '%s'" x)
  | _ -> Ok s
