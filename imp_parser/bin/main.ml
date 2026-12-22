let () =
  match Imp_parser.Parser.parse (In_channel.input_all stdin) with
  | Ok _ -> print_endline "Parsed successfully"
  | Error message ->
      prerr_endline ("Parse error: " ^ message);
      exit 1
