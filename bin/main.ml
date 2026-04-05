let () =
  if Array.length Sys.argv < 2
  then (
    Printf.eprintf "Usage: rox <file.rox>\n";
    exit 1);
  let filename = Sys.argv.(1) in
  let ic = open_in filename in
  let lexbuf = Lexing.from_channel ic in
  lexbuf.Lexing.lex_curr_p
  <- { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = filename };
  try
    let program = Rox.Parser.program Rox.Lexer.token lexbuf in
    let _env = Rox.Infer_program.infer_program program in
    Printf.printf "Type-checking succeeded\n";
    close_in ic
  with
  | Rox.Infer_error.Type_error (loc, msg) ->
    Printf.eprintf
      "Type error at %s:%d:%d: %s\n"
      loc.Rox.Ast.filename
      loc.Rox.Ast.line_start
      loc.Rox.Ast.col_start
      msg;
    close_in ic;
    exit 1
  | Rox.Parser.Error ->
    let pos = lexbuf.Lexing.lex_curr_p in
    Printf.eprintf
      "Parse error at %s:%d:%d\n"
      pos.Lexing.pos_fname
      pos.Lexing.pos_lnum
      (pos.Lexing.pos_cnum - pos.Lexing.pos_bol);
    close_in ic;
    exit 1
  | Rox.Lexer.Lexer_error msg ->
    Printf.eprintf "Lexer error: %s\n" msg;
    close_in ic;
    exit 1
;;
