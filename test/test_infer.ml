(** Comprehensive type inference tests using expect tests *)

open Rox

(** Helper to type-check a program and show inferred types *)
let type_check_and_show str =
  try
    let lexbuf = Lexing.from_string str in
    lexbuf.Lexing.lex_curr_p <- { lexbuf.Lexing.lex_curr_p with Lexing.pos_fname = "test" };
    let program = Parser.program Lexer.token lexbuf in
    let env = Infer.infer_program program in
    Printf.printf "Type-checking succeeded\n";
    Type_env.print_env env
  with
  | Infer.Type_error (loc, msg) ->
    Printf.printf "Type error at line %d, col %d: %s\n" loc.Ast.line_start loc.Ast.col_start msg
  | Parser.Error ->
    Printf.printf "Parse error\n"
  | Lexer.Lexer_error msg ->
    Printf.printf "Lexer error: %s\n" msg
;;

(** Test literals *)
let%expect_test "integer literal" =
  type_check_and_show "42";
  [%expect
    {|
    Type-checking succeeded
    _ : int |}]
;;

let%expect_test "boolean literals" =
  type_check_and_show "true";
  [%expect
    {|
    Type-checking succeeded
    _ : bool |}];
  type_check_and_show "false";
  [%expect
    {|
    Type-checking succeeded
    _ : bool |}]
;;

let%expect_test "unit literal" =
  type_check_and_show "()";
  [%expect
    {|
    Type-checking succeeded
    _ : unit |}]
;;

(** Test simple functions *)
let%expect_test "identity function" =
  type_check_and_show "let id = fun x -> x";
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a |}]
;;
(* CR: We should include syntactic sugar for function definitions. You should be able to write:

     let id x = x

   and have it mean the same as:

     let id = fun x -> x
*)

let%expect_test "const function" =
  type_check_and_show "let const = fun x -> fun y -> x";
  [%expect
    {|
    Type-checking succeeded
    const : 'a -> 'b -> 'a |}]
;;

let%expect_test "compose function" =
  type_check_and_show "let compose = fun f -> fun g -> fun x -> f (g x)";
  [%expect
    {|
    Type-checking succeeded
    compose : ('a -> 'b) -> ('c -> 'a) -> 'c -> 'b |}]
;;

(** Test let-polymorphism *)
let%expect_test "polymorphic identity applied to different types" =
  type_check_and_show
    {|
let id = fun x -> x
let a = id 42
let b = id true
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    a : int
    b : bool |}]
;;

let%expect_test "polymorphic function used polymorphically" =
  type_check_and_show
    {|
let apply_twice = fun f -> fun x -> f (f x)
let inc = fun x -> x + 1
let not_fn = fun b -> if b then false else true
let a = apply_twice inc 0
let b = apply_twice not_fn true
|};
  [%expect
    {|
    Type-checking succeeded
    apply_twice : ('a -> 'a) -> 'a -> 'a
    inc : int -> int
    not_fn : bool -> bool
    a : int
    b : bool |}]
;;

(** Test tuples *)
let%expect_test "pair" =
  type_check_and_show "let pair = (1, true)";
  [%expect
    {|
    Type-checking succeeded
    pair : int * bool |}]
;;

let%expect_test "triple" =
  type_check_and_show "let triple = (1, true, ())";
  [%expect
    {|
    Type-checking succeeded
    triple : int * bool * unit |}]
;;

let%expect_test "polymorphic pair" =
  type_check_and_show "let mkpair = fun x -> fun y -> (x, y)";
  [%expect
    {|
    Type-checking succeeded
    mkpair : 'a -> 'b -> 'a * 'b |}]
;;

let%expect_test "fst and snd" =
  type_check_and_show
    {|
let fst = fun p -> match p with | (x, y) -> x
let snd = fun p -> match p with | (x, y) -> y
|};
  [%expect
    {|
    Type-checking succeeded
    fst : 'a * 'b -> 'a
    snd : 'a * 'b -> 'b |}]
;;

(** Test option type *)
let%expect_test "option type definition" =
  type_check_and_show "type 'a option = None | Some of 'a";
  [%expect
    {|
    Type-checking succeeded
    None : 'a option
    Some : 'a -> 'a option |}]
;;

let%expect_test "option constructors" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
let x = None
let y = Some 42
|};
  [%expect
    {|
    Type-checking succeeded
    None : 'a option
    Some : 'a -> 'a option
    x : 'a option
    y : int option |}]
;;

let%expect_test "map_option" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
let map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)
|};
  [%expect
    {|
    Type-checking succeeded
    None : 'a option
    Some : 'a -> 'a option
    map_option : ('a -> 'b) -> 'a option -> 'b option |}]
;;

(** Test list type *)
let%expect_test "list type definition" =
  type_check_and_show "type 'a list = Nil | Cons of 'a * 'a list";
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list |}]
;;

let%expect_test "list construction" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let lst = Cons (1, Cons (2, Cons (3, Nil)))
|};
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    lst : int list |}]
;;

let%expect_test "map function" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)
|};
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    map : ('a -> 'b) -> 'a list -> 'b list |}]
;;

let%expect_test "length function" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs
|};
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    length : 'a list -> int |}]
;;

let%expect_test "fold_left function" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec fold_left = fun f -> fun acc -> fun lst ->
  match lst with
  | Nil -> acc
  | Cons (x, xs) -> fold_left f (f acc x) xs
|};
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    fold_left : ('a -> 'b -> 'a) -> 'a -> 'b list -> 'a |}]
;;

(** Test recursive functions *)
let%expect_test "factorial" =
  type_check_and_show
    {|
let rec factorial = fun n ->
  if n = 0 then 1 else n * factorial (n - 1)
|};
  [%expect
    {|
    Type-checking succeeded
    factorial : int -> int |}]
;;

let%expect_test "fibonacci" =
  type_check_and_show
    {|
let rec fib = fun n ->
  if n = 0 then 0
  else if n = 1 then 1
  else fib (n - 1) + fib (n - 2)
|};
  [%expect
    {|
    Type-checking succeeded
    fib : int -> int |}]
;;

(** Test binary operators *)
let%expect_test "arithmetic operators" =
  type_check_and_show "let add = fun x -> fun y -> x + y";
  [%expect
    {|
    Type-checking succeeded
    add : int -> int -> int |}]
;;

let%expect_test "comparison operators" =
  type_check_and_show "let eq = fun x -> fun y -> x = y";
  [%expect
    {|
    Type-checking succeeded
    eq : 'a -> 'a -> bool |}]
;;
(* CR: We should not have a polymorphic comparison operator. Let's
   just provide an integer comparison operator. *)

let%expect_test "logical operators" =
  type_check_and_show "let and_fn = fun x -> fun y -> x && y";
  [%expect
    {|
    Type-checking succeeded
    and_fn : bool -> bool -> bool |}]
;;

(** Test conditionals *)
let%expect_test "simple if" =
  type_check_and_show "let abs = fun x -> if x < 0 then -x else x";
  [%expect
    {|
    Type-checking succeeded
    abs : int -> int |}]
;;

let%expect_test "polymorphic conditional" =
  type_check_and_show "let choose = fun b -> fun x -> fun y -> if b then x else y";
  [%expect
    {|
    Type-checking succeeded
    choose : bool -> 'a -> 'a -> 'a |}]
;;

(** Test pattern matching *)
let%expect_test "match on literal" =
  type_check_and_show
    {|
let is_zero = fun n ->
  match n with
  | 0 -> true
  | _ -> false
|};
  [%expect
    {|
    Type-checking succeeded
    is_zero : int -> bool |}]
;;

let%expect_test "match on tuple" =
  type_check_and_show
    {|
let swap = fun p ->
  match p with
  | (x, y) -> (y, x)
|};
  [%expect
    {|
    Type-checking succeeded
    swap : 'a * 'b -> 'b * 'a |}]
;;

(** Test complex scenarios *)
let%expect_test "church numerals (partial)" =
  type_check_and_show
    {|
let zero = fun f -> fun x -> x
let succ = fun n -> fun f -> fun x -> f (n f x)
|};
  [%expect
    {|
    Type-checking succeeded
    zero : 'a -> 'b -> 'b
    succ : (('a -> 'b) -> 'a -> 'b) -> ('a -> 'b) -> 'a -> 'b |}]
;;

let%expect_test "tree type" =
  type_check_and_show
    {|
type 'a tree = Leaf | Node of 'a * 'a tree * 'a tree
let rec sum_tree = fun t ->
  match t with
  | Leaf -> 0
  | Node (x, left, right) -> x + sum_tree left + sum_tree right
|};
  [%expect
    {|
    Type-checking succeeded
    Leaf : 'a tree
    Node : 'a * 'a tree * 'a tree -> 'a tree
    sum_tree : int tree -> int |}]
;;

(** Test type errors *)
let%expect_test "type error: applying non-function" =
  type_check_and_show "let x = 42 in x x";
  [%expect
    {|
    Type error at line 1, col ...: Cannot apply non-function type int |}]
;;

let%expect_test "type error: if branches have different types" =
  type_check_and_show "if true then 1 else false";
  [%expect
    {|
    Type error at line 1, col ...: If branches have different types: int and bool |}]
;;

let%expect_test "type error: operator type mismatch" =
  type_check_and_show "1 + true";
  [%expect
    {|
    Type error at line 1, col ...: Type mismatch: expected int but got bool |}]
;;

let%expect_test "type error: infinite type" =
  type_check_and_show "let omega = fun x -> x x";
  [%expect
    {|
    Type error at line 1, col ...: Occurs check failed (infinite type) |}]
;;

let%expect_test "type error: undefined variable" =
  type_check_and_show "foo";
  [%expect
    {|
    Type error at line 1, col ...: Undefined variable: foo |}]
;;

let%expect_test "type error: constructor not defined" =
  type_check_and_show "Some 42";
  [%expect
    {|
    Type error at line 1, col ...: Undefined constructor: Some |}]
;;

let%expect_test "type error: wrong constructor arity" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
let x = Some (1, 2)
|};
  (* This should succeed - Some takes one argument which is a tuple *)
  [%expect
    {|
    Type-checking succeeded
    None : 'a option
    Some : 'a -> 'a option
    x : (int * int) option |}]
;;

let%expect_test "type error: pattern type mismatch" =
  type_check_and_show
    {|
let x = match 42 with
  | true -> 1
  | false -> 0
|};
  [%expect
    {|
    Type error at line ..., col ...: Pattern type bool doesn't match scrutinee type int |}]
;;

(** Test value restriction *)
let%expect_test "value restriction: function application is not a value" =
  type_check_and_show
    {|
let id = fun x -> x
let app = id id
let x = app 42
let y = app true
|};
  (* app should be monomorphic because id id is not a syntactic value *)
  [%expect
    {|
    Type error at line ..., col ...: Type mismatch when generalizing non-value |}]
;;

let%expect_test "value restriction: syntactic values can be polymorphic" =
  type_check_and_show
    {|
let id = fun x -> x
let pair = (id, id)
let x = match pair with | (f, g) -> (f 42, g true)
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    pair : ('a -> 'a) * ('b -> 'b)
    x : int * bool |}]
;;

(** Test examples from docs *)
let%expect_test "complete example: option utilities" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a

let map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some x -> Some (f x)

let get_or_else = fun default -> fun opt ->
  match opt with
  | None -> default
  | Some x -> x

let x = map_option (fun n -> n + 1) (Some 41)
let y = get_or_else 0 None
|};
  [%expect
    {|
    Type-checking succeeded
    None : 'a option
    Some : 'a -> 'a option
    map_option : ('a -> 'b) -> 'a option -> 'b option
    get_or_else : 'a -> 'a option -> 'a
    x : int option
    y : int |}]
;;

let%expect_test "complete example: list utilities" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

let rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)

let rec filter = fun pred -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) ->
      if pred x then Cons (x, filter pred xs)
      else filter pred xs

let rec append = fun lst1 -> fun lst2 ->
  match lst1 with
  | Nil -> lst2
  | Cons (x, xs) -> Cons (x, append xs lst2)
|};
  [%expect
    {|
    Type-checking succeeded
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    map : ('a -> 'b) -> 'a list -> 'b list
    filter : ('a -> bool) -> 'a list -> 'a list
    append : 'a list -> 'a list -> 'a list |}]
;;

let%expect_test "complete example: result type" =
  type_check_and_show
    {|
type ('a, 'b) result = Ok of 'a | Error of 'b

let map_result = fun f -> fun res ->
  match res with
  | Error e -> Error e
  | Ok x -> Ok (f x)

let bind_result = fun f -> fun res ->
  match res with
  | Error e -> Error e
  | Ok x -> f x
|};
  [%expect
    {|
    Type-checking succeeded
    Ok : 'a -> ('a, 'b) result
    Error : 'b -> ('a, 'b) result
    map_result : ('a -> 'b) -> ('a, 'c) result -> ('b, 'c) result
    bind_result : ('a -> ('b, 'c) result) -> ('a, 'c) result -> ('b, 'c) result |}]
;;
