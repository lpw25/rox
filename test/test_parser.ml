(** Comprehensive parser tests using expect tests *)

open Rox

(** Helper to parse a string and show the AST *)
let parse_and_show str =
  try
    let lexbuf = Lexing.from_string str in
    let program = Parser.program Lexer.token lexbuf in
    print_endline (Ast.show_program program)
  with
  | Parser.Error ->
    let pos = Lexing.lexeme_start_p (Lexing.from_string str) in
    Printf.printf "Parse error at line %d, column %d\n" pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol)
  | Lexer.Lexer_error msg -> Printf.printf "Lexer error: %s\n" msg
;;

(** Test literals *)
let%expect_test "integer literal" =
  parse_and_show "42";
  [%expect {| ((Expr ((value (Lit (Int 42))) (loc ...)))) |}]
;;

let%expect_test "boolean literals" =
  parse_and_show "true";
  [%expect {| ((Expr ((value (Lit (Bool true))) (loc ...)))) |}];
  parse_and_show "false";
  [%expect {| ((Expr ((value (Lit (Bool false))) (loc ...)))) |}]
;;

let%expect_test "unit literal" =
  parse_and_show "()";
  [%expect {| ((Expr ((value (Lit Unit)) (loc ...)))) |}]
;;

(** Test variables *)
let%expect_test "variable reference" =
  parse_and_show "x";
  [%expect {| ((Expr ((value (Var x)) (loc ...)))) |}]
;;

(** Test function application *)
let%expect_test "simple application" =
  parse_and_show "f x";
  [%expect
    {| ((Expr ((value (App ((value (Var f)) (loc ...)) ((value (Var x)) (loc ...)))) (loc ...)))) |}]
;;

let%expect_test "multiple application" =
  parse_and_show "f x y";
  [%expect
    {|
    ((Expr
      ((value
        (App
         ((value (App ((value (Var f)) (loc ...)) ((value (Var x)) (loc ...))))
          (loc ...))
         ((value (Var y)) (loc ...))))
       (loc ...)))) |}]
;;

let%expect_test "application with parentheses" =
  parse_and_show "f (g x)";
  [%expect
    {|
    ((Expr
      ((value
        (App ((value (Var f)) (loc ...))
         ((value (App ((value (Var g)) (loc ...)) ((value (Var x)) (loc ...))))
          (loc ...))))
       (loc ...)))) |}]
;;

(** Test lambda expressions *)
let%expect_test "simple lambda" =
  parse_and_show "fun x -> x";
  [%expect
    {|
    ((Expr
      ((value
        (Fun ((value (Var x)) (loc ...)) ((value (Var x)) (loc ...))))
       (loc ...)))) |}]
;;

let%expect_test "curried lambda" =
  parse_and_show "fun x -> fun y -> x";
  [%expect
    {|
    ((Expr
      ((value
        (Fun ((value (Var x)) (loc ...))
         ((value
           (Fun ((value (Var y)) (loc ...)) ((value (Var x)) (loc ...))))
          (loc ...))))
       (loc ...)))) |}]
;;

let%expect_test "lambda with tuple pattern" =
  parse_and_show "fun (x, y) -> x";
  [%expect
    {|
    ((Expr
      ((value
        (Fun
         ((value (Tuple (((value (Var x)) (loc ...)) ((value (Var y)) (loc ...)))))
          (loc ...))
         ((value (Var x)) (loc ...))))
       (loc ...)))) |}]
;;

(** Test let bindings *)
let%expect_test "simple let" =
  parse_and_show "let x = 42 in x";
  [%expect
    {|
    [Expr {value = Let (
      {value = (Var "x"; ...},
      {value = Lit (Int 42); ...},
      {value = Var "x"; ...}); loc = ...}] |}]
;;

let%expect_test "let with function" =
  parse_and_show "let id = fun x -> x in id 42";
  [%expect
    {|
    [Expr {value = Let (
      {value = (Var "id"; ...},
      {value = Fun (...); ...},
      {value = App ({value = Var "id"; ...}, {value = Lit (Int 42); ...}); ...}); loc = ...}] |}]
;;

let%expect_test "recursive let" =
  parse_and_show "let rec fact = fun n -> if n = 0 then 1 else n * fact (n - 1) in fact 5";
  [%expect
    {|
    [Expr {value = LetRec (
      "fact",
      {value = Fun (...); ...},
      {value = App ({value = Var "fact"; ...}, {value = Lit (Int 5); ...}); ...}); loc = ...}] |}]
;;

(** Test tuples *)
let%expect_test "pair" =
  parse_and_show "(1, 2)";
  [%expect
    {|
    [Expr {value = (Tuple [
      {value = Lit (Int 1); ...};
      {value = Lit (Int 2); ...}]; loc = ...}] |}]
;;

let%expect_test "triple" =
  parse_and_show "(1, 2, 3)";
  [%expect
    {|
    [Expr {value = (Tuple [
      {value = Lit (Int 1); ...};
      {value = Lit (Int 2); ...};
      {value = Lit (Int 3); ...}]; loc = ...}] |}]
;;

let%expect_test "nested tuples" =
  parse_and_show "((1, 2), (3, 4))";
  [%expect
    {|
    [Expr {value = (Tuple [
      {value = (Tuple [...]; ...};
      {value = (Tuple [...]; ...}]; loc = ...}] |}]
;;

(** Test constructors *)
let%expect_test "nullary constructor" =
  parse_and_show "None";
  [%expect {| [Expr {value = (Con ("None", None); loc = ...}] |}]
;;

let%expect_test "constructor with argument" =
  parse_and_show "Some 42";
  [%expect
    {|
    [Expr {value = (Con ("Some", Some {value = Lit (Int 42); ...}); loc = ...}] |}]
;;

let%expect_test "constructor application chain" =
  parse_and_show "Cons (1, Cons (2, Nil))";
  [%expect
    {|
    [Expr {value = (Con ("Cons", Some {value = (Tuple [...]; ...}); loc = ...}] |}]
;;

(** Test conditionals *)
let%expect_test "if expression" =
  parse_and_show "if true then 1 else 0";
  [%expect
    {|
    [Expr {value = If (
      {value = Lit (Bool true); ...},
      {value = Lit (Int 1); ...},
      {value = Lit (Int 0); ...}); loc = ...}] |}]
;;

let%expect_test "nested if" =
  parse_and_show "if x then if y then 1 else 2 else 3";
  [%expect
    {|
    [Expr {value = If (
      {value = Var "x"; ...},
      {value = If (...); ...},
      {value = Lit (Int 3); ...}); loc = ...}] |}]
;;

(** Test pattern matching *)
let%expect_test "simple match" =
  parse_and_show "match x with | None -> 0 | Some y -> y";
  [%expect
    {|
    [Expr {value = Match (
      {value = Var "x"; ...},
      [({value = (Con ("None", None); ...}, {value = Lit (Int 0); ...});
       ({value = (Con ("Some", Some {value = (Var "y"; ...}); ...}, {value = Var "y"; ...})]); loc = ...}] |}]
;;

let%expect_test "match on tuple" =
  parse_and_show "match pair with | (x, y) -> x + y";
  [%expect
    {|
    [Expr {value = Match (
      {value = Var "pair"; ...},
      [({value = (Tuple [{value = (Var "x"; ...}; {value = (Var "y"; ...}]; ...},
        {value = Binop (Add, {value = Var "x"; ...}, {value = Var "y"; ...}); ...})]); loc = ...}] |}]
;;

let%expect_test "match on literal" =
  parse_and_show "match n with | 0 -> true | _ -> false";
  [%expect
    {|
    [Expr {value = Match (
      {value = Var "n"; ...},
      [({value = (Lit (Int 0); ...}, {value = Lit (Bool true); ...});
       ({value = Wild; ...}, {value = Lit (Bool false); ...})]); loc = ...}] |}]
;;

(** Test binary operators *)
let%expect_test "arithmetic operators" =
  parse_and_show "1 + 2";
  [%expect
    {|
    [Expr {value = Binop (Add, {value = Lit (Int 1); ...}, {value = Lit (Int 2); ...}); loc = ...}] |}];
  parse_and_show "3 - 4";
  [%expect
    {|
    [Expr {value = Binop (Sub, {value = Lit (Int 3); ...}, {value = Lit (Int 4); ...}); loc = ...}] |}];
  parse_and_show "5 * 6";
  [%expect
    {|
    [Expr {value = Binop (Mul, {value = Lit (Int 5); ...}, {value = Lit (Int 6); ...}); loc = ...}] |}];
  parse_and_show "7 / 8";
  [%expect
    {|
    [Expr {value = Binop (Div, {value = Lit (Int 7); ...}, {value = Lit (Int 8); ...}); loc = ...}] |}]
;;

let%expect_test "comparison operators" =
  parse_and_show "x = y";
  [%expect
    {|
    [Expr {value = Binop (Eq, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}];
  parse_and_show "x <> y";
  [%expect
    {|
    [Expr {value = Binop (Neq, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}];
  parse_and_show "x < y";
  [%expect
    {|
    [Expr {value = Binop (Lt, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}];
  parse_and_show "x <= y";
  [%expect
    {|
    [Expr {value = Binop (Le, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}];
  parse_and_show "x > y";
  [%expect
    {|
    [Expr {value = Binop (Gt, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}];
  parse_and_show "x >= y";
  [%expect
    {|
    [Expr {value = Binop (Ge, {value = Var "x"; ...}, {value = Var "y"; ...}); loc = ...}] |}]
;;

let%expect_test "logical operators" =
  parse_and_show "true && false";
  [%expect
    {|
    [Expr {value = Binop (And, {value = Lit (Bool true); ...}, {value = Lit (Bool false); ...}); loc = ...}] |}];
  parse_and_show "true || false";
  [%expect
    {|
    [Expr {value = Binop (Or, {value = Lit (Bool true); ...}, {value = Lit (Bool false); ...}); loc = ...}] |}]
;;

(** Test operator precedence *)
let%expect_test "precedence: multiplication before addition" =
  parse_and_show "1 + 2 * 3";
  [%expect
    {|
    [Expr {value = Binop (Add,
      {value = Lit (Int 1); ...},
      {value = Binop (Mul, {value = Lit (Int 2); ...}, {value = Lit (Int 3); ...}); ...}); loc = ...}] |}]
;;

let%expect_test "precedence: parentheses override" =
  parse_and_show "(1 + 2) * 3";
  [%expect
    {|
    [Expr {value = Binop (Mul,
      {value = Binop (Add, {value = Lit (Int 1); ...}, {value = Lit (Int 2); ...}); ...},
      {value = Lit (Int 3); ...}); loc = ...}] |}]
;;

let%expect_test "precedence: comparison before logical" =
  parse_and_show "x > 0 && y < 10";
  [%expect
    {|
    [Expr {value = Binop (And,
      {value = Binop (Gt, {value = Var "x"; ...}, {value = Lit (Int 0); ...}); ...},
      {value = Binop (Lt, {value = Var "y"; ...}, {value = Lit (Int 10); ...}); ...}); loc = ...}] |}]
;;

(** Test associativity *)
let%expect_test "left associativity: subtraction" =
  parse_and_show "10 - 5 - 2";
  [%expect
    {|
    [Expr {value = Binop (Sub,
      {value = Binop (Sub, {value = Lit (Int 10); ...}, {value = Lit (Int 5); ...}); ...},
      {value = Lit (Int 2); ...}); loc = ...}] |}]
;;

let%expect_test "right associativity: logical and" =
  parse_and_show "a && b && c";
  [%expect
    {|
    [Expr {value = Binop (And,
      {value = Var "a"; ...},
      {value = Binop (And, {value = Var "b"; ...}, {value = Var "c"; ...}); ...}); loc = ...}] |}]
;;

(** Test type declarations *)
let%expect_test "simple enum type" =
  parse_and_show "type color = Red | Green | Blue";
  [%expect
    {|
    [Type {value = {
      type_name = "color";
      type_params = [];
      constructors = [
        {con_name = "Red"; con_arg = None};
        {con_name = "Green"; con_arg = None};
        {con_name = "Blue"; con_arg = None}
      ]}; loc = ...}] |}]
;;

let%expect_test "parameterized type" =
  parse_and_show "type 'a option = None | Some of 'a";
  [%expect
    {|
    [Type {value = {
      type_name = "option";
      type_params = ["'a"];
      constructors = [
        {con_name = "None"; con_arg = None};
        {con_name = "Some"; con_arg = Some ((Var "'a")}
      ]}; loc = ...}] |}]
;;

let%expect_test "recursive type" =
  parse_and_show "type 'a list = Nil | Cons of 'a * 'a list";
  [%expect
    {|
    [Type {value = {
      type_name = "list";
      type_params = ["'a"];
      constructors = [
        {con_name = "Nil"; con_arg = None};
        {con_name = "Cons"; con_arg = Some ((Tuple [(Var "'a"; (App ([(Var "'a"], "list")])}
      ]}; loc = ...}] |}]
;;

let%expect_test "multi-parameter type" =
  parse_and_show "type ('a, 'b) result = Ok of 'a | Error of 'b";
  [%expect
    {|
    [Type {value = {
      type_name = "result";
      type_params = ["'a"; "'b"];
      constructors = [
        {con_name = "Ok"; con_arg = Some ((Var "'a")};
        {con_name = "Error"; con_arg = Some ((Var "'b")}
      ]}; loc = ...}] |}]
;;

(** Test top-level declarations *)
let%expect_test "top-level let" =
  parse_and_show "let x = 42";
  [%expect
    {|
    [Let (
      {value = (Var "x"; ...},
      {value = Lit (Int 42); ...})] |}]
;;

let%expect_test "top-level recursive let" =
  parse_and_show "let rec factorial = fun n -> if n = 0 then 1 else n * factorial (n - 1)";
  [%expect
    {|
    [LetRec (
      "factorial",
      {value = Fun (...); ...})] |}]
;;

(** Test complete programs *)
let%expect_test "program: option type and function" =
  parse_and_show
    {|
type 'a option = None | Some of 'a

let map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)
|};
  [%expect
    {|
    [Type {...};
     Let ({value = (Var "map_option"; ...}, {value = Fun (...); ...})] |}]
;;

let%expect_test "program: list type and functions" =
  parse_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

let rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)

let rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs
|};
  [%expect
    {|
    [Type {...};
     LetRec ("map", {value = Fun (...); ...});
     LetRec ("length", {value = Fun (...); ...})] |}]
;;

let%expect_test "program: polymorphic functions" =
  parse_and_show
    {|
let id = fun x -> x
let const = fun x -> fun y -> x
let compose = fun f -> fun g -> fun x -> f (g x)
|};
  [%expect
    {|
    [Let ({value = (Var "id"; ...}, {value = Fun (...); ...});
     Let ({value = (Var "const"; ...}, {value = Fun (...); ...});
     Let ({value = (Var "compose"; ...}, {value = Fun (...); ...})] |}]
;;

(** Test error cases *)
let%expect_test "missing closing paren" =
  parse_and_show "(1 + 2";
  [%expect {| Parse error at line 1, column ... |}]
;;

let%expect_test "incomplete if expression" =
  parse_and_show "if true then 1";
  [%expect {| Parse error at line 1, column ... |}]
;;

let%expect_test "incomplete match" =
  parse_and_show "match x with";
  [%expect {| Parse error at line 1, column ... |}]
;;
