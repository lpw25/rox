(* Comprehensive lexer tests using expect tests *)

open Rox

(* Helper to tokenize a string and show tokens *)
let tokenize_and_show str =
  let lexbuf = Lexing.from_string str in
  let rec collect_tokens acc =
    try
      let tok = Lexer.token lexbuf in
      (* Check if we've reached EOF *)
      match tok with
      | Parser.EOF -> List.rev (tok :: acc)
      | _ -> collect_tokens (tok :: acc)
    with
    | Lexer.Lexer_error msg ->
      print_endline ("Lexer error: " ^ msg);
      List.rev acc
  in
  let tokens = collect_tokens [] in
  List.iter (fun tok -> print_endline (Lexer.string_of_token tok)) tokens
;;

(* Test identifiers *)
let%expect_test "lowercase identifiers" =
  tokenize_and_show "x foo bar_baz x' x''";
  [%expect
    {|
    IDENT(x)
    IDENT(foo)
    IDENT(bar_baz)
    IDENT(x')
    IDENT(x'')
    EOF |}]
;;

let%expect_test "uppercase identifiers" =
  tokenize_and_show "None Some Cons Nil MyType";
  [%expect
    {|
    UIDENT(None)
    UIDENT(Some)
    UIDENT(Cons)
    UIDENT(Nil)
    UIDENT(MyType)
    EOF |}]
;;

let%expect_test "type variables" =
  tokenize_and_show "'a 'b 'key 'value 'a'";
  [%expect
    {|
    TVAR('a)
    TVAR('b)
    TVAR('key)
    TVAR('value)
    TVAR('a')
    EOF |}]
;;

(* Test keywords *)
let%expect_test "keywords" =
  tokenize_and_show "let rec in fun match with type if then else of true false val end";
  [%expect
    {|
    LET
    REC
    IN
    FUN
    MATCH
    WITH
    TYPE
    IF
    THEN
    ELSE
    OF
    TRUE
    FALSE
    VAL
    END
    EOF |}]
;;

let%expect_test "keywords vs identifiers" =
  tokenize_and_show "let letter letting";
  [%expect {|
    LET
    IDENT(letter)
    IDENT(letting)
    EOF |}]
;;

(* Test literals *)
let%expect_test "integer literals" =
  tokenize_and_show "0 1 42 123 9999";
  [%expect {|
    INT(0)
    INT(1)
    INT(42)
    INT(123)
    INT(9999)
    EOF |}]
;;

let%expect_test "boolean literals" =
  tokenize_and_show "true false";
  [%expect {|
    TRUE
    FALSE
    EOF |}]
;;

let%expect_test "unit literal" =
  tokenize_and_show "()";
  [%expect {|
    LPAREN
    RPAREN
    EOF |}]
;;

(* Test operators *)
let%expect_test "arithmetic operators" =
  tokenize_and_show "+ - * /";
  [%expect {|
    PLUS
    MINUS
    TIMES
    DIV
    EOF |}]
;;

let%expect_test "comparison operators" =
  tokenize_and_show "= <> < <= > >=";
  [%expect {|
    EQUAL
    NEQ
    LT
    LE
    GT
    GE
    EOF |}]
;;

let%expect_test "logical operators" =
  tokenize_and_show "&& ||";
  [%expect {|
    AND
    OR
    EOF |}]
;;

let%expect_test "bivariance markers" =
  tokenize_and_show "+- -+";
  [%expect {|
    PLUSMINUS
    PLUSMINUS
    EOF |}]
;;

let%expect_test "strict covariance marker" =
  tokenize_and_show "++ +";
  [%expect {|
    PLUSPLUS
    PLUS
    EOF |}]
;;

(* Test delimiters *)
let%expect_test "delimiters" =
  tokenize_and_show "( ) { } , | -> * : == ==>";
  [%expect
    {|
    LPAREN
    RPAREN
    LBRACE
    RBRACE
    COMMA
    BAR
    ARROW
    TIMES
    COLON
    EQUALEQUAL
    IMPLIES
    EOF |}]
;;

let%expect_test "formula-specific tokens" =
  tokenize_and_show "not true ==> false";
  [%expect {|
    NOT
    TRUE
    IMPLIES
    FALSE
    EOF |}]
;;

(* Test comments *)
let%expect_test "simple comment" =
  tokenize_and_show "(* this is a comment *) x";
  [%expect {|
    IDENT(x)
    EOF |}]
;;

let%expect_test "nested comments" =
  tokenize_and_show "(* outer (* inner *) still outer *) y";
  [%expect {|
    IDENT(y)
    EOF |}]
;;

let%expect_test "multiple comments" =
  tokenize_and_show "x (* comment 1 *) y (* comment 2 *) z";
  [%expect {|
    IDENT(x)
    IDENT(y)
    IDENT(z)
    EOF |}]
;;

(* Test whitespace handling *)
let%expect_test "whitespace" =
  tokenize_and_show "x   y\n\tz\r\na";
  [%expect {|
    IDENT(x)
    IDENT(y)
    IDENT(z)
    IDENT(a)
    EOF |}]
;;

(* Test complex expressions *)
let%expect_test "function definition" =
  tokenize_and_show "val id = fun x -> x";
  [%expect
    {|
    VAL
    IDENT(id)
    EQUAL
    FUN
    IDENT(x)
    ARROW
    IDENT(x)
    EOF |}]
;;

let%expect_test "pattern match" =
  tokenize_and_show "match x with | None -> 0 | Some y -> y end";
  [%expect
    {|
    MATCH
    IDENT(x)
    WITH
    BAR
    UIDENT(None)
    ARROW
    INT(0)
    BAR
    UIDENT(Some)
    IDENT(y)
    ARROW
    IDENT(y)
    END
    EOF |}]
;;

let%expect_test "type definition" =
  tokenize_and_show "type 'a option = None | Some of 'a";
  [%expect
    {|
    TYPE
    TVAR('a)
    IDENT(option)
    EQUAL
    UIDENT(None)
    BAR
    UIDENT(Some)
    OF
    TVAR('a)
    EOF |}]
;;

let%expect_test "arithmetic expression" =
  tokenize_and_show "1 + 2 * 3 - 4 / 5";
  [%expect
    {|
    INT(1)
    PLUS
    INT(2)
    TIMES
    INT(3)
    MINUS
    INT(4)
    DIV
    INT(5)
    EOF |}]
;;

let%expect_test "tuple" =
  tokenize_and_show "(1, 2, 3)";
  [%expect
    {|
    LPAREN
    INT(1)
    COMMA
    INT(2)
    COMMA
    INT(3)
    RPAREN
    EOF |}]
;;

let%expect_test "if expression" =
  tokenize_and_show "if x > 0 then x else -x end";
  [%expect
    {|
    IF
    IDENT(x)
    GT
    INT(0)
    THEN
    IDENT(x)
    ELSE
    MINUS
    IDENT(x)
    END
    EOF |}]
;;

(* Test error cases *)
let%expect_test "invalid character" =
  tokenize_and_show "x @ y";
  [%expect {|
    Lexer error: Unexpected character: '@'
    IDENT(x) |}]
;;

let%expect_test "unterminated comment" =
  tokenize_and_show "(* unterminated";
  [%expect {| Lexer error: Unterminated comment |}]
;;

(* Test position tracking *)
let%expect_test "position tracking" =
  let lexbuf = Lexing.from_string "let\nid\n=" in
  let _tok1 = Lexer.token lexbuf in
  let pos1 = lexbuf.Lexing.lex_curr_p in
  print_endline
    (Printf.sprintf
       "Token 1: line %d, col %d"
       pos1.pos_lnum
       (pos1.pos_cnum - pos1.pos_bol));
  let _tok2 = Lexer.token lexbuf in
  let pos2 = lexbuf.Lexing.lex_curr_p in
  print_endline
    (Printf.sprintf
       "Token 2: line %d, col %d"
       pos2.pos_lnum
       (pos2.pos_cnum - pos2.pos_bol));
  let _tok3 = Lexer.token lexbuf in
  let pos3 = lexbuf.Lexing.lex_curr_p in
  print_endline
    (Printf.sprintf
       "Token 3: line %d, col %d"
       pos3.pos_lnum
       (pos3.pos_cnum - pos3.pos_bol));
  [%expect
    {|
    Token 1: line 1, col 3
    Token 2: line 2, col 2
    Token 3: line 3, col 1 |}]
;;

(* Test complete programs *)
let%expect_test "complete program: option type" =
  tokenize_and_show
    {|
type 'a option = None | Some of 'a

val map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)
  end
|};
  [%expect
    {|
    TYPE
    TVAR('a)
    IDENT(option)
    EQUAL
    UIDENT(None)
    BAR
    UIDENT(Some)
    OF
    TVAR('a)
    VAL
    IDENT(map_option)
    EQUAL
    FUN
    IDENT(f)
    ARROW
    FUN
    IDENT(opt)
    ARROW
    MATCH
    IDENT(opt)
    WITH
    BAR
    UIDENT(None)
    ARROW
    UIDENT(None)
    BAR
    UIDENT(Some)
    IDENT(x)
    ARROW
    UIDENT(Some)
    LPAREN
    IDENT(f)
    IDENT(x)
    RPAREN
    END
    EOF |}]
;;

let%expect_test "complete program: list functions" =
  tokenize_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs
  end
|};
  [%expect
    {|
    TYPE
    TVAR('a)
    IDENT(list)
    EQUAL
    UIDENT(Nil)
    BAR
    UIDENT(Cons)
    OF
    TVAR('a)
    TIMES
    TVAR('a)
    IDENT(list)
    VAL
    REC
    IDENT(length)
    EQUAL
    FUN
    IDENT(lst)
    ARROW
    MATCH
    IDENT(lst)
    WITH
    BAR
    UIDENT(Nil)
    ARROW
    INT(0)
    BAR
    UIDENT(Cons)
    LPAREN
    UNDERSCORE
    COMMA
    IDENT(xs)
    RPAREN
    ARROW
    INT(1)
    PLUS
    IDENT(length)
    IDENT(xs)
    END
    EOF |}]
;;
