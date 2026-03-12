(* parse_only.ml *)
let () =
  prerr_endline "[parse_only] start";
  let lexbuf = Lexing.from_channel stdin in
  try
    prerr_endline "[parse_only] calling parser...";
    let ast = Parser.main Lexer.token lexbuf in
    prerr_endline "[parse_only] parsed OK";
    (* 不依赖 Past.print_expr，先保证一定有输出 *)
    print_endline "[parse_only] done";
    (* 如果你想打印 AST，再打开下面这行（可能会因为 Past 的打印器不全而崩） *)
    print_endline(Past.string_of_expr ast);
    (*Past.print_expr ast; print_newline ();*)
  with
  | Failure msg ->
      Printf.eprintf "[parse_only] Failure: %s\n" msg;
      exit 1
  | e ->
      Printf.eprintf "[parse_only] Exn: %s\n" (Printexc.to_string e);
      exit 1