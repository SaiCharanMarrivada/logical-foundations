type chartype = White | Digit | Other | Alpha

let ( let* ) = Result.bind

let classify = function
  | 'a' .. 'z' | 'A' .. 'Z' | '_' -> Alpha
  | '0' .. '9' -> Digit
  | ' ' | '\r' | '\n' | '\t' -> White
  | _ -> Other

let is_alpha c = classify c = Alpha
let is_digit c = classify c = Digit 

let rec take_while_list f s =
  match s () with
  | Seq.Nil -> ([], s)
  | Seq.Cons (h, t) ->
      if f h then
        let prefix, remaining = take_while_list f t in
        (h :: prefix, remaining)
      else ([], s)

let expect c s =
  match s () with
  | Seq.Nil -> Error (Printf.sprintf "Expected '%c', got EOF" c)
  | Seq.Cons (h, rest) ->
      if h = c then Ok rest
      else Error (Printf.sprintf "Expected '%c', got '%c'" c h)

let tokenize s =
  let rec tokenize_helper s result =
    match s () with
    | Seq.Nil -> Ok (List.rev result)
    | Seq.Cons (h, rest) -> (
        match classify h with
        | White ->
            tokenize_helper
              (Seq.drop_while (fun c -> classify c = White) s)
              result
        | Alpha ->
            let token, s' =
              take_while_list
                (fun c ->
                  let t = classify c in
                  t = Alpha || t = Digit)
                s
            in
            tokenize_helper s' (token :: result)
        | Digit ->
            let token, s' = take_while_list (fun c -> classify c = Digit) s in
            tokenize_helper s' (token :: result)
        | Other -> (
            match h with
            | ('+' | '*' | '-' | '(' | ')' | '=' | '>' | '~' | ';') as c ->
                tokenize_helper rest ([ c ] :: result)
            | ('&' | '|') as c ->
                let* rest = expect c rest in
                tokenize_helper rest ([ c; c ] :: result)
            | ':' ->
                let* rest = expect '=' rest in
                tokenize_helper rest ([ ':'; '=' ] :: result)
            | '<' -> (
                match expect '=' rest with
                | Ok rest -> tokenize_helper rest ([ '<'; '=' ] :: result)
                | Error _ ->
                    let* rest = expect '>' rest in
                    tokenize_helper rest ([ '<'; '>' ] :: result))
            | c -> Error (Printf.sprintf "Unexpected '%c' token" c)))
  in
  let* r = tokenize_helper (String.to_seq s) [] in
  Ok (List.map (fun l -> l |> List.to_seq |> String.of_seq) r)
