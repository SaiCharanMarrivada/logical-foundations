open OUnit2
open Imp_parser
open Ast

let x = Var "x"
let y = Var "y"
let z = Var "z"
let n i = Number i

let show_tokens = function
  | Ok tokens -> "Ok [" ^ String.concat "; " tokens ^ "]"
  | Error message -> "Error: " ^ message

let show_result = function
  | Ok _ -> "Ok <ast>"
  | Error message -> "Error: " ^ message

let lexes (input, expected) =
  input >:: fun _ ->
  assert_equal ~printer:show_tokens (Ok expected) (Lexer.tokenize input)

let lex_fails input =
  input >:: fun _ ->
  match Lexer.tokenize input with
  | Error _ -> ()
  | Ok _ as result -> assert_failure ("expected an error, got " ^ show_tokens result)

let parses (input, expected) =
  input >:: fun _ ->
  assert_equal ~printer:show_result (Ok expected) (Parser.parse input)

(* Expressions only occur inside statements, so wrap them in one. *)
let parses_aexpr (input, expected) =
  parses ("x := " ^ input, Assign ("x", expected))

let parses_bexpr (input, expected) =
  parses ("while " ^ input ^ " do skip end", While (expected, Skip))

let rejects (input, message) =
  Printf.sprintf "%S" input >:: fun _ ->
  assert_equal ~printer:show_result (Error message) (Parser.parse input)

let lexer_tests =
  "lexer"
  >::: List.map lexes
         [
           ("", []);
           (" \t\r\n ", []);
           ("abc _a1 B2", [ "abc"; "_a1"; "B2" ]);
           ("12abc", [ "12"; "abc" ]);
           ("x:=1;y:=2", [ "x"; ":="; "1"; ";"; "y"; ":="; "2" ]);
           ("+-*()", [ "+"; "-"; "*"; "("; ")" ]);
           ("= <> <= > ~ &&", [ "="; "<>"; "<="; ">"; "~"; "&&" ]);
           ("~~", [ "~"; "~" ]);
           ("x>=1", [ "x"; ">"; "="; "1" ]);
         ]
       @ List.map lex_fails [ "#"; "&"; "|"; ":"; "<"; "x : = 1" ]

let aexpr_tests =
  "arithmetic"
  >::: List.map parses_aexpr
         [
           ("0", n 0);
           ("007", n 7);
           ("y", y);
           ("1 + 2 * 3", Add (n 1, Mul (n 2, n 3)));
           ("1 * 2 + 3", Add (Mul (n 1, n 2), n 3));
           ("10 - 3 - 2", Sub (Sub (n 10, n 3), n 2));
           ("10 - 3 + 2", Add (Sub (n 10, n 3), n 2));
           ("x * y * z", Mul (Mul (x, y), z));
           ("x - y * z - 1", Sub (Sub (x, Mul (y, z)), n 1));
           ("(1 + 2) * 3", Mul (Add (n 1, n 2), n 3));
           ("10 - (3 - 2)", Sub (n 10, Sub (n 3, n 2)));
           ("((((y))))", y);
           (string_of_int max_int, n max_int);
         ]

let bexpr_tests =
  "boolean"
  >::: List.map parses_bexpr
         [
           ("true", True);
           ("false", False);
           ("x = 1", Eq (x, n 1));
           ("x <> 1", Ne (x, n 1));
           ("x <= 1", Le (x, n 1));
           ("x > 1", Gt (x, n 1));
           ("x + 1 <= y * 2", Le (Add (x, n 1), Mul (y, n 2)));
           ("true && false && true", And (And (True, False), True));
           ("true && (false && true)", And (True, And (False, True)));
           ("~true && false", And (Not True, False));
           ("~(true && false)", Not (And (True, False)));
           ("~~true", Not (Not True));
           ("~x = 1", Not (Eq (x, n 1)));
           (* '(' may open a boolean or an arithmetic expression. *)
           ("(x = 1)", Eq (x, n 1));
           ("(x + 1) = 2", Eq (Add (x, n 1), n 2));
           ("((x)) = 2", Eq (x, n 2));
           ("(x = 1) && (y = 2)", And (Eq (x, n 1), Eq (y, n 2)));
         ]

let stmt_tests =
  let assign_x = Assign ("x", n 1) in
  "statements"
  >::: List.map parses
         [
           ("skip", Skip);
           ("  skip\n", Skip);
           ("skipx := 1", Assign ("skipx", n 1));
           ("skip; x := 1; skip", Sequence (Skip, Sequence (assign_x, Skip)));
           ( "if x = 1 then skip; x := 1 else skip end",
             If (Eq (x, n 1), Sequence (Skip, assign_x), Skip) );
           ( "while true do if false then skip else x := 1 end end; skip",
             Sequence (While (True, If (False, Skip, assign_x)), Skip) );
         ]

let error_tests =
  "errors"
  >::: List.map rejects
         [
           ("", "Expected identifier, got EOF");
           ("1 := 2", "Expected identifier, got '1'");
           ("x := 1;", "Expected identifier, got EOF");
           ("x = 1", "Expected ':=', got '='");
           ("skip skip", "Expected EOF, got 'skip'");
           ("x := 12abc", "Expected EOF, got 'abc'");
           ("skip := 1", "Expected EOF, got ':='");
           ("end := 1", "Keyword 'end' cannot be used as an identifier");
           ("x := true", "Keyword 'true' cannot be used as an identifier");
           ("x := 1 +", "Expected primary arithmetic expression");
           ("x := (1 + 2", "Expected ')', got EOF");
           ("x := 99999999999999999999", "Failed to parse the number");
           ("while true do skip", "Expected 'end', got EOF");
           ("if true then skip end", "Expected 'else', got 'end'");
           ("while x do skip end", "Expected one of '=', '<>', '<=', '>'");
           ("while x = y = z do skip end", "Expected 'do', got '='");
           ("while x >= 1 do skip end", "Expected primary arithmetic expression");
           ("while true || false do skip end", "Expected 'do', got '||'");
           ("x := 1 # 2", "Unexpected '#' token");
         ]

let () =
  run_test_tt_main
    ("imp_parser"
    >::: [ lexer_tests; aexpr_tests; bexpr_tests; stmt_tests; error_tests ])
