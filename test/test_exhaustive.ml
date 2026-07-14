(*Pattern exhaustiveness tests using expect tests *)

open Rox

(*Helper to type-check a program and show inferred types *)
let type_check_and_show str =
  try
    let lexbuf = Lexing.from_string str in
    lexbuf.Lexing.lex_curr_p
    <- { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = "test" };
    let program = Parser.program Lexer.token lexbuf in
    let env = Infer_program.infer_program program in
    Printf.printf "Type-checking succeeded\n";
    Env.print_env env
  with
  | Infer_error.Type_error (loc, msg) ->
    Printf.printf
      "Type error at line %d, col %d: %s\n"
      loc.Ast.line_start
      loc.Ast.col_start
      msg
;;

let%expect_test "exhaustive: bool with both literals" =
  type_check_and_show
    {|
val _ = fun b ->
  match b with
  | true -> 1
  | false -> 0
  end
|};
  [%expect {|
    Type-checking succeeded
    _ : bool -> int |}]
;;

let%expect_test "non-exhaustive: bool missing false" =
  type_check_and_show {|
val _ = fun b ->
  match b with
  | true -> 1
  end
|};
  [%expect
    {|
    Type error at line 3, col 2: Pattern match is not exhaustive.
    Example value not matched: false |}]
;;

let%expect_test "non-exhaustive: variant missing constructor" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun o ->
  match o with
  | None -> 0
  end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: Some (_) |}]
;;

let%expect_test "exhaustive: option both cases" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun o ->
  match o with
  | None -> 0
  | Some (_) -> 1
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : 'a option -> int |}]
;;

let%expect_test "non-exhaustive: list missing Nil" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
val _ = fun lst ->
  match lst with
  | Cons (_, _) -> 1
  end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: Nil |}]
;;

let%expect_test "non-exhaustive: int always open" =
  type_check_and_show
    {|
val _ = fun (n : int) ->
  match n with
  | 0 -> 1
  | 1 -> 2
  end
|};
  [%expect
    {|
    Type error at line 3, col 2: Pattern match is not exhaustive.
    Example value not matched: _ |}]
;;

let%expect_test "exhaustive: int with wildcard" =
  type_check_and_show
    {|
val _ = fun (n : int) ->
  match n with
  | 0 -> 1
  | _ -> 0
  end
|};
  [%expect {|
    Type-checking succeeded
    _ : int -> int |}]
;;

let%expect_test "non-exhaustive: unit-less tuple combination" =
  type_check_and_show
    {|
val _ = fun (p : bool * bool) ->
  match p with
  | (true, true) -> 1
  | (false, false) -> 0
  end
|};
  [%expect
    {|
    Type error at line 3, col 2: Pattern match is not exhaustive.
    Example value not matched: (false, true) |}]
;;

let%expect_test "exhaustive: nested variant" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (x : (int option) option) ->
  match x with
  | None -> 0
  | Some (None) -> 1
  | Some (Some (_)) -> 2
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : int option option -> int |}]
;;

let%expect_test "non-exhaustive: nested missing" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (x : (int option) option) ->
  match x with
  | None -> 0
  | Some (Some (_)) -> 2
  end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: Some (None) |}]
;;

let%expect_test "non-exhaustive: val binding with constructor pattern" =
  type_check_and_show {|
type 'a option = None | Some of 'a
val (Some (x)) = Some (42)
|};
  [%expect
    {|
    Type error at line 3, col 4: Pattern match is not exhaustive.
    Example value not matched: None |}]
;;

let%expect_test "non-exhaustive: lambda parameter" =
  type_check_and_show {|
type 'a option = None | Some of 'a
val _ = fun (Some (x)) -> x
|};
  [%expect
    {|
    Type error at line 3, col 12: Pattern match is not exhaustive.
    Example value not matched: None |}]
;;

let%expect_test "non-exhaustive: val f param" =
  type_check_and_show {|
type 'a option = None | Some of 'a
val unwrap (Some (x)) = x
|};
  [%expect
    {|
    Type error at line 3, col 11: Pattern match is not exhaustive.
    Example value not matched: None |}]
;;

let%expect_test "non-exhaustive: let binding" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ =
  let Some (x) = Some (42) in
  x
|};
  [%expect
    {|
    Type error at line 4, col 6: Pattern match is not exhaustive.
    Example value not matched: None |}]
;;

let%expect_test "exhaustive: tuple pattern is always complete" =
  type_check_and_show {|
val _ = fun p ->
  match p with
  | (x, y) -> x
  end
|};
  [%expect {|
    Type-checking succeeded
    _ : 'a * 'b -> 'a |}]
;;

let%expect_test "exhaustive: unit pattern" =
  type_check_and_show {|
val _ = fun u ->
  match u with
  | () -> 0
  end
|};
  [%expect {|
    Type-checking succeeded
    _ : unit -> int |}]
;;

let%expect_test "non-exhaustive: unit appears in tuple witness" =
  type_check_and_show
    {|
val _ = fun (p : unit * int) ->
  match p with
  | ((), 0) -> 1
  end
|};
  [%expect
    {|
    Type error at line 3, col 2: Pattern match is not exhaustive.
    Example value not matched: ((), _) |}]
;;

let%expect_test "non-exhaustive: constructor arg in witness needs parens" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (x : (int option) option) ->
  match x with
  | None -> 0
  | Some (None) -> 1
  end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: Some (Some (_)) |}]
;;

let%expect_test "non-exhaustive: wildcard column in witness path" =
  type_check_and_show
    {|
val _ = fun (p : bool * int) ->
  match p with
  | (_, 0) -> 1
  end
|};
  [%expect
    {|
    Type error at line 3, col 2: Pattern match is not exhaustive.
    Example value not matched: (_, _) |}]
;;

let%expect_test "non-exhaustive: wildcard in specialize" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (p : bool option * int) ->
  match p with
  | (Some (true), _) -> 1
  | (_, 0) -> 2
  | (None, _) -> 3
  end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: (Some (false), _) |}]
;;
