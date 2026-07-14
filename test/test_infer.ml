(*Comprehensive type inference tests using expect tests *)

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
  | Parser.Error -> Printf.printf "Parse error\n"
  | Lexer.Lexer_error msg -> Printf.printf "Lexer error: %s\n" msg
;;

(*Test literals *)
let%expect_test "integer literal" =
  type_check_and_show "val _ = 42";
  [%expect {|
    Type-checking succeeded
    _ : int |}]
;;

let%expect_test "boolean literals" =
  type_check_and_show "val _ = true";
  [%expect {|
    Type-checking succeeded
    _ : bool |}];
  type_check_and_show "val _ = false";
  [%expect {|
    Type-checking succeeded
    _ : bool |}]
;;

let%expect_test "unit literal" =
  type_check_and_show "val _ = ()";
  [%expect {|
    Type-checking succeeded
    _ : unit |}]
;;

(*Test simple functions *)
let%expect_test "identity function" =
  type_check_and_show "val id = fun x -> x";
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a |}]
;;

let%expect_test "identity function with sugar" =
  type_check_and_show "val id x = x";
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a |}]
;;

let%expect_test "const function" =
  type_check_and_show "val const = fun x -> fun y -> x";
  [%expect {|
    Type-checking succeeded
    const : 'a -> 'b -> 'a |}]
;;

let%expect_test "compose function" =
  type_check_and_show "val compose = fun f -> fun g -> fun x -> f (g x)";
  [%expect
    {|
    Type-checking succeeded
    compose : ('a -> 'b) -> ('c -> 'a) -> 'c -> 'b |}]
;;

(*Test let-polymorphism *)
let%expect_test "polymorphic identity applied to different types" =
  type_check_and_show {|
val id = fun x -> x
val a = id 42
val b = id true
|};
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a
    a : int
    b : bool |}]
;;

let%expect_test "polymorphic function used polymorphically" =
  type_check_and_show
    {|
val apply_twice = fun f -> fun x -> f (f x)
val inc = fun x -> x + 1
val not_fn = fun b -> if b then false else true end
val a = apply_twice inc 0
val b = apply_twice not_fn true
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

(*Test tuples *)
let%expect_test "pair" =
  type_check_and_show "val pair = (1, true)";
  [%expect {|
    Type-checking succeeded
    pair : int * bool |}]
;;

let%expect_test "triple" =
  type_check_and_show "val triple = (1, true, ())";
  [%expect {|
    Type-checking succeeded
    triple : int * bool * unit |}]
;;

let%expect_test "polymorphic pair" =
  type_check_and_show "val mkpair = fun x -> fun y -> (x, y)";
  [%expect {|
    Type-checking succeeded
    mkpair : 'a -> 'b -> 'a * 'b |}]
;;

let%expect_test "fst and snd" =
  type_check_and_show
    {|
val fst = fun p -> match p with | (x, y) -> x end
val snd = fun p -> match p with | (x, y) -> y end
|};
  [%expect
    {|
    Type-checking succeeded
    fst : 'a * 'b -> 'a
    snd : 'a * 'b -> 'b |}]
;;

(*Test option type *)
let%expect_test "option type definition" =
  type_check_and_show "type 'a option = None | Some of 'a";
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option |}]
;;

let%expect_test "option constructors" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val x = None
val y = Some (42)
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    x : 'a option
    y : int option |}]
;;

let%expect_test "map_option" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some (x) -> Some (f x)
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    map_option : ('a -> 'b) -> 'a option -> 'b option |}]
;;

(*Test list type *)
let%expect_test "list type definition" =
  type_check_and_show "type 'a list = Nil | Cons of 'a * 'a list";
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list |}]
;;

let%expect_test "list construction" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
val lst = Cons (1, Cons (2, Cons (3, Nil)))
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    lst : int list |}]
;;

let%expect_test "map function" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
val rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    map : ('a -> 'b) -> 'a list -> 'b list |}]
;;

let%expect_test "length function" =
  type_check_and_show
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
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    length : 'a list -> int |}]
;;

let%expect_test "fold_left function" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
val rec fold_left = fun f -> fun acc -> fun lst ->
  match lst with
  | Nil -> acc
  | Cons (x, xs) -> fold_left f (f acc x) xs
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    fold_left : ('a -> 'b -> 'a) -> 'a -> 'b list -> 'a |}]
;;

(*Test recursive functions *)
let%expect_test "factorial" =
  type_check_and_show
    {|
val rec factorial = fun n ->
  if n = 0 then 1 else n * factorial (n - 1) end
|};
  [%expect {|
    Type-checking succeeded
    factorial : int -> int |}]
;;

let%expect_test "fibonacci" =
  type_check_and_show
    {|
val rec fib = fun n ->
  if n = 0 then 0
  else if n = 1 then 1
  else fib (n - 1) + fib (n - 2) end end
|};
  [%expect {|
    Type-checking succeeded
    fib : int -> int |}]
;;

let%expect_test "expression-level let rec" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val _ =
  let rec length lst =
    match lst with
    | Nil -> 0
    | Cons (_, xs) -> 1 + length xs
    end
  in
  length (Cons (1, Cons (2, Nil)))
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    _ : int |}]
;;

let%expect_test "expression-level let rec non-function" =
  type_check_and_show {|
val _ =
  let rec x = 42 in
  x
|};
  [%expect
    {|
    Type error at line 3, col 14: Recursive definitions must be functions |}]
;;

let%expect_test "top-level val rec non-function" =
  type_check_and_show {|
val rec x = 42
|};
  [%expect
    {|
    Type error at line 2, col 12: Recursive definitions must be functions |}]
;;

let%expect_test "top-level val rec non-function non-value" =
  type_check_and_show {|
val id = fun x -> x
val rec f = id id
|};
  [%expect {| Type error at line 3, col 12: Recursive definitions must be functions |}]
;;

let%expect_test "top-level val rec with type-annotated function body" =
  type_check_and_show {|
val rec f = (fun x -> f x : int -> int)
|};
  [%expect {|
    Type-checking succeeded
    f : int -> int |}]
;;

(*Test binary operators *)
let%expect_test "arithmetic operators" =
  type_check_and_show "val add = fun x -> fun y -> x + y";
  [%expect {|
    Type-checking succeeded
    add : int -> int -> int |}]
;;

let%expect_test "comparison operators" =
  type_check_and_show "val eq = fun x -> fun y -> x = y";
  [%expect {|
    Type-checking succeeded
    eq : int -> int -> bool |}]
;;

let%expect_test "logical operators" =
  type_check_and_show "val and_fn = fun x -> fun y -> x && y";
  [%expect {|
    Type-checking succeeded
    and_fn : bool -> bool -> bool |}]
;;

(*Test conditionals *)
let%expect_test "simple if" =
  type_check_and_show "val abs = fun x -> if x < 0 then -x else x end";
  [%expect {|
    Type-checking succeeded
    abs : int -> int |}]
;;

let%expect_test "polymorphic conditional" =
  type_check_and_show "val choose = fun b -> fun x -> fun y -> if b then x else y end";
  [%expect {|
    Type-checking succeeded
    choose : bool -> 'a -> 'a -> 'a |}]
;;

(*Test pattern matching *)
let%expect_test "match on literal" =
  type_check_and_show
    {|
val is_zero = fun n ->
  match n with
  | 0 -> true
  | _ -> false
  end
|};
  [%expect {|
    Type-checking succeeded
    is_zero : int -> bool |}]
;;

let%expect_test "match on tuple" =
  type_check_and_show {|
val swap = fun p ->
  match p with
  | (x, y) -> (y, x)
  end
|};
  [%expect {|
    Type-checking succeeded
    swap : 'a * 'b -> 'b * 'a |}]
;;

(*Test complex scenarios *)
let%expect_test "church numerals (partial)" =
  type_check_and_show
    {|
val zero = fun f -> fun x -> x
val succ = fun n -> fun f -> fun x -> f (n f x)
|};
  [%expect
    {|
    Type-checking succeeded
    zero : 'a -> 'b -> 'b
    succ : (('a -> 'b) -> 'c -> 'a) -> ('a -> 'b) -> 'c -> 'b |}]
;;

let%expect_test "tree type" =
  type_check_and_show
    {|
type 'a tree = Leaf | Node of 'a * 'a tree * 'a tree
val rec sum_tree = fun t ->
  match t with
  | Leaf -> 0
  | Node (x, left, right) -> x + sum_tree left + sum_tree right
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a tree
    Leaf : 'a tree
    Node : 'a * 'a tree * 'a tree -> 'a tree
    sum_tree : int tree -> int |}]
;;

let%expect_test "many type variables" =
  type_check_and_show
    {|
val f a b c d e g h i j k l m n o p q r s t u v w x y z extra = a
|};
  [%expect
    {|
    Type-checking succeeded
    f : 'a -> 'b -> 'c -> 'd -> 'e -> 'f -> 'g -> 'h -> 'i -> 'j -> 'k -> 'l -> 'm -> 'n -> 'o -> 'p -> 'q -> 'r -> 's -> 't -> 'u -> 'v -> 'w -> 'x -> 'y -> 'z -> 'a |}]
;;

let%expect_test "more than 26 type variables" =
  type_check_and_show
    {|
val f a b c d e g h i j k l m n o p q r s t u v w x y z aa bb = (a, bb)
|};
  [%expect
    {|
    Type-checking succeeded
    f : 'a -> 'b -> 'c -> 'd -> 'e -> 'f -> 'g -> 'h -> 'i -> 'j -> 'k -> 'l -> 'm -> 'n -> 'o -> 'p -> 'q -> 'r -> 's -> 't -> 'u -> 'v -> 'w -> 'x -> 'y -> 'z -> 'a1 -> 'a * 'a1 |}]
;;

let%expect_test "multi-param type constructor" =
  type_check_and_show {|
type ('a, 'b) pair = Pair of 'a * 'b

val p = Pair (1, true)
|};
  [%expect
    {|
    Type-checking succeeded
    type (++'a, ++'b) pair
    Pair : 'a * 'b -> ('a, 'b) pair
    p : (int, bool) pair |}]
;;

let%expect_test "complex multi-param type args" =
  type_check_and_show
    {|
type ('a, 'b) pair = Pair of 'a * 'b

val f = fun x -> Pair ((fun y -> y), (1, 2))
|};
  [%expect
    {|
    Type-checking succeeded
    type (++'a, ++'b) pair
    Pair : 'a * 'b -> ('a, 'b) pair
    f : 'a -> (('b -> 'b), (int * int)) pair |}]
;;

(* Multi-arg constructor with an arrow arg — exercises the paren-wrap
   branch in [Print.string_of_constructor] for arrow args. *)
let%expect_test "constructor with arrow arg among multiple args" =
  type_check_and_show {|
type 'a callback = K of ('a -> int) * 'a
|};
  [%expect
    {|
    Type-checking succeeded
    type 'a callback
    K : ('a -> int) * 'a -> 'a callback |}]
;;

(*Test type errors *)
let%expect_test "type error: applying non-function" =
  type_check_and_show "val _ = let x = 42 in x x";
  [%expect {| Type error at line 1, col 22: Cannot apply non-function type int |}]
;;

let%expect_test "type error: if branches have different types" =
  type_check_and_show "val _ = if true then 1 else false end";
  [%expect
    {| Type error at line 1, col 8: If branches have different types: int and bool |}]
;;

let%expect_test "type error: operator type mismatch" =
  type_check_and_show "val _ = 1 + true";
  [%expect {| Type error at line 1, col 8: Type mismatch: Type mismatch |}]
;;

let%expect_test "type error: infinite type" =
  type_check_and_show "val omega = fun x -> x x";
  [%expect {| Type error at line 1, col 21: Occurs check failed (infinite type) |}]
;;

let%expect_test "type error: occurs check in let expression" =
  type_check_and_show {|
val _ = let f x = x x in f
|};
  [%expect {| Type error at line 2, col 18: Occurs check failed (infinite type) |}]
;;

let%expect_test "type error: occurs check through variant type" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val f x = Cons (x, x)
|};
  [%expect
    {| Type error at line 4, col 10: Occurs check failed (infinite type): Cannot unify 'a list with 'a |}]
;;

let%expect_test "type error: undefined variable" =
  type_check_and_show "val _ = foo";
  [%expect {| Type error at line 1, col 8: Undefined variable: foo |}]
;;

let%expect_test "type error: constructor not defined" =
  type_check_and_show "val _ = Some (42)";
  [%expect {| Type error at line 1, col 8: Undefined constructor: Some |}]
;;

let%expect_test "constructor with tuple argument" =
  type_check_and_show {|
type 'a option = None | Some of 'a
val x = Some ((1, 2))
|};
  (* With n-ary constructors, [Some (1, 2)] would be a 2-arg call;
     passing a tuple as the single argument requires an extra pair of
     parentheses. *)
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    x : (int * int) option |}]
;;

let%expect_test "type error: constructor requires argument" =
  type_check_and_show {|
type 'a option = None | Some of 'a

val f = Some
|};
  [%expect
    {| Type error at line 4, col 8: Constructor Some expects 1 argument but got 0 |}]
;;

let%expect_test "type error: nullary constructor given argument" =
  type_check_and_show {|
type t = A | B

val _ = A 1
|};
  [%expect {| Type error at line 4, col 8: Cannot apply non-function type t |}]
;;

let%expect_test "type error: nullary constructor given argument (parameterised)" =
  type_check_and_show {|
type 'a list = Nil | Cons of 'a * 'a list

val _ = Nil 42
|};
  [%expect {| Type error at line 4, col 8: Cannot apply non-function type 'a list |}]
;;

let%expect_test "type error: pattern type mismatch" =
  type_check_and_show {|
val x = match 42 with
  | true -> 1
  | false -> 0
  end
|};
  [%expect
    {| Type error at line 3, col 4: Pattern type bool doesn't match scrutinee type int |}]
;;

let%expect_test "type error: pattern type mismatch in constructor" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a

val _ = match Some (1) with | Some (true) -> 0 | _ -> 1 end
|};
  [%expect
    {| Type error at line 4, col 30: Pattern type bool option doesn't match scrutinee type int option |}]
;;

let%expect_test "type error: pattern type mismatch in list constructor" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val _ = match Cons (1, Nil) with | Cons (true, _) -> 0 | _ -> 1 end
|};
  [%expect
    {| Type error at line 4, col 35: Pattern type bool list doesn't match scrutinee type int list |}]
;;

let%expect_test "type error: constructor pattern arg mismatch" =
  type_check_and_show
    {|
type t = Foo of int

val _ = match Foo (1) with | Foo (true) -> 0 end
|};
  [%expect {| Type error at line 4, col 29: Type mismatch |}]
;;

let%expect_test "type error: undefined constructor in pattern" =
  type_check_and_show {|
val _ = match 42 with | Foo -> 0 end
|};
  [%expect {| Type error at line 2, col 24: Undefined constructor: Foo |}]
;;

let%expect_test "type error: nullary constructor given argument in pattern" =
  type_check_and_show {|
type t = A | B

val _ = match A with | A (1) -> 0 | B -> 1 end
|};
  [%expect
    {| Type error at line 4, col 23: Constructor A expects 0 arguments but got 1 |}]
;;

let%expect_test "type error: constructor with wrong number of args" =
  type_check_and_show {|
type 'a list = Nil | Cons of 'a * 'a list

val _ = Cons (1)
|};
  [%expect
    {| Type error at line 4, col 8: Constructor Cons expects 2 arguments but got 1 |}]
;;

let%expect_test "single-arg constructor applied to a function value" =
  type_check_and_show {|
type 'a box = Box of 'a
val b = Box (fun x -> x)
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box
    b : ('a -> 'a) box |}]
;;

let%expect_test "type error: constructor missing argument in pattern" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a

val _ = match Some (1) with | Some -> 0 | None -> 1 end
|};
  [%expect
    {| Type error at line 4, col 30: Constructor Some expects 1 argument but got 0 |}]
;;

let%expect_test "type error: function argument type mismatch" =
  type_check_and_show {|
val f = fun (x : int) -> x
val _ = f true
|};
  [%expect {| Type error at line 3, col 8: Type mismatch: Type mismatch |}]
;;

let%expect_test "type error: inline function argument type mismatch" =
  type_check_and_show {|
val _ = (fun (x : int) -> x) true
|};
  [%expect {| Type error at line 2, col 8: Type mismatch: Type mismatch |}]
;;

let%expect_test "type error: match body type mismatch" =
  type_check_and_show {|
val _ = match 1 with | 0 -> 1 | _ -> true end
|};
  [%expect {| Type error at line 2, col 37: Type mismatch: Cannot unify int with bool |}]
;;

let%expect_test "type error: pattern constraint type mismatch" =
  type_check_and_show {|
val _ = fun (x : int) -> (x : bool)
|};
  [%expect {| Type error at line 2, col 25: Type mismatch: Cannot unify int with bool |}]
;;

let%expect_test "type error: unbound type variable in type declaration" =
  type_check_and_show {|
type t = Foo of 'a
|};
  [%expect {| Type error at line 0, col 0: Unbound type variable 'a |}]
;;

(*Test value restriction *)
let%expect_test "value restriction: function application is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val app = id id
val x = app 42
val y = app true
|};
  (* app should be monomorphic because id id is not a syntactic value *)
  [%expect {| Type error at line 5, col 8: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: syntactic values can be polymorphic" =
  type_check_and_show
    {|
val id = fun x -> x
val pair = (id, id)
val x = match pair with | (f, g) -> (f 42, g true) end
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    pair : ('a -> 'a) * ('b -> 'b)
    x : int * bool |}]
;;

let%expect_test "value restriction: variable is a value" =
  type_check_and_show {|
val id = fun x -> x
val f = id
val _ = (f 1, f true)
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: literal is a value" =
  type_check_and_show {|
val x = 42
|};
  [%expect {|
    Type-checking succeeded
    x : int |}]
;;

let%expect_test "value restriction: lambda is a value" =
  type_check_and_show {|
val f = fun x -> x
val _ = (f 1, f true)
|};
  [%expect {|
    Type-checking succeeded
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: nullary constructor is a value" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val x = None
val _ = (Some 1, x)
val _ = (Some true, x)
|};
  [%expect
    {|
    Type error at line 4, col 9: Constructor Some expects 1 argument but got 0 |}]
;;

let%expect_test "value restriction: constructor with value argument is a value" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val x = Some (fun y -> y)
val _ = match x with | None -> 0 | Some f -> f 42 end
val _ = match x with | None -> true | Some f -> f true end
|};
  [%expect {|
    Parse error |}]
;;

let%expect_test "value restriction: tuple of values is a value" =
  type_check_and_show
    {|
val id = fun x -> x
val pair = (id, id)
val _ =
  let (f, g) = pair in
  (f 1, g true)
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    pair : ('a -> 'a) * ('b -> 'b)
    _ : int * bool |}]
;;

let%expect_test "value restriction: type annotation on value is a value" =
  type_check_and_show {|
val id = (fun x -> x : 'a -> 'a)
val _ = (id 1, id true)
|};
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: application is not a value" =
  type_check_and_show {|
val id = fun x -> x
val f = id id
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: let-in with value body is a value" =
  type_check_and_show {|
val f = let x = 1 in fun y -> y
val _ = (f 1, f true)
|};
  [%expect {|
    Type-checking succeeded
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: let-in with params is a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = let g x = id id in fun y -> y
val _ = (f 1, f true)
|};
  [%expect
    {|
    Type-checking succeeded
    id : 'a -> 'a
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: if with value branches is a value" =
  type_check_and_show
    {|
val f = if true then fun x -> x else fun x -> x end
val _ = (f 1, f true)
|};
  [%expect {|
    Type-checking succeeded
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: match with value scrutinee and bodies is a value" =
  type_check_and_show
    {|
val f = match () with | () -> fun x -> x end
val _ = (f 1, f true)
|};
  [%expect {|
    Type-checking succeeded
    f : 'a -> 'a
    _ : int * bool |}]
;;

let%expect_test "value restriction: let-in with non-value body is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = let x = 1 in id id
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: if with one non-value branch is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = if true then fun x -> x else id id end
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: if with other non-value branch is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = if true then id id else fun x -> x end
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: match with non-value body is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = match () with | () -> id id end
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: match with non-value scrutinee is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val f = match id id with | _ -> fun x -> x end
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 4, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: constructor with non-value argument is not a value" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val id = fun x -> x
val x = Some (id id)
val _ = match x with | None -> 0 | Some f -> f 42 end
val _ = match x with | None -> true | Some f -> f true end
|};
  [%expect {| Parse error |}]
;;

let%expect_test "value restriction: tuple with non-value element is not a value" =
  type_check_and_show
    {|
val id = fun x -> x
val pair = (id id, id id)
val (f, g) = pair
val _ = (f 1, f true)
|};
  [%expect {| Type error at line 5, col 14: Type mismatch: Type mismatch |}]
;;

let%expect_test "value restriction: expression let rec with non-value body" =
  type_check_and_show {|
val id = fun x -> x
val _ =
  let rec f x = f x in
  id id
|};
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a
    _ : 'a -> 'a |}]
;;

let%expect_test "value restriction: expression let rec with non-generalized binding" =
  type_check_and_show
    {|
val id = fun x -> x
val _ =
  let rec f x = x in
  let g = id id in
  (g 1, g true)
|};
  [%expect {| Type error at line 6, col 8: Type mismatch: Type mismatch |}]
;;

(*Test type annotations *)
let%expect_test "type annotation on literal" =
  type_check_and_show "val x = (42 : int)";
  [%expect {|
    Type-checking succeeded
    x : int |}]
;;

let%expect_test "type annotation on function" =
  type_check_and_show "val id = (fun x -> x : int -> int)";
  [%expect {|
    Type-checking succeeded
    id : int -> int |}]
;;

let%expect_test "type annotation error" =
  type_check_and_show "val x = (42 : bool)";
  [%expect {| Type error at line 1, col 8: Type mismatch: Cannot unify int with bool |}]
;;

let%expect_test "type annotation with type variable" =
  type_check_and_show "val id = (fun x -> x : 'a -> 'a)";
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a |}]
;;

let%expect_test "type annotation with unbound type variable" =
  type_check_and_show {|
val _ = (42 : 'a)
|};
  [%expect {|
    Type-checking succeeded
    _ : int |}]
;;

let%expect_test "type annotation with unbound type" =
  type_check_and_show {|
val _ = (42 : nonexistent)
|};
  [%expect {| Type error at line 0, col 0: Unbound type nonexistent |}]
;;

let%expect_test "pattern annotation" =
  type_check_and_show "val f = fun (x : int) -> x + 1";
  [%expect {|
    Type-checking succeeded
    f : int -> int |}]
;;

let%expect_test "pattern annotation on val binder" =
  type_check_and_show "val (x : int) = 1";
  [%expect {|
    Type-checking succeeded
    x : int |}]
;;

(*Test complete examples *)
let%expect_test "complete example: option utilities" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a

val map_option = fun f -> fun opt ->
  match opt with
  | None -> None
  | Some (x) -> Some (f x)
  end

val get_or_else = fun default -> fun opt ->
  match opt with
  | None -> default
  | Some x -> x
  end

val x = map_option (fun n -> n + 1) (Some 41)
val y = get_or_else 0 None
|};
  [%expect {|
    Parse error |}]
;;

let%expect_test "complete example: list utilities" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)
  end

val rec filter = fun pred -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) ->
      if pred x then Cons (x, filter pred xs)
      else filter pred xs end
  end

val rec append = fun lst1 -> fun lst2 ->
  match lst1 with
  | Nil -> lst2
  | Cons (x, xs) -> Cons (x, append xs lst2)
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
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

val map_result = fun f -> fun res ->
  match res with
  | Error e -> Error e
  | Ok x -> Ok (f x)
  end

val bind_result = fun f -> fun res ->
  match res with
  | Error e -> Error e
  | Ok x -> f x
  end
|};
  [%expect {|
    Parse error |}]
;;

(* Type alias tests *)

let%expect_test "simple type alias" =
  type_check_and_show {|
type int_pair == int * int

val p = ((1, 2) : int_pair)
|};
  [%expect {|
    Type-checking succeeded
    type int_pair
    p : int * int |}]
;;

let%expect_test "parameterised type alias" =
  type_check_and_show {|
type 'a pair == 'a * 'a

val p = ((1, 2) : int pair)
|};
  [%expect {|
    Type-checking succeeded
    type ++'a pair
    p : int * int |}]
;;

let%expect_test "type alias for function type" =
  type_check_and_show
    {|
type 'a predicate == 'a -> bool

val is_zero = (fun x -> x = 0 : int predicate)
|};
  [%expect
    {|
    Type-checking succeeded
    type -'a predicate
    is_zero : int -> bool |}]
;;

let%expect_test "type alias used in constructor type" =
  type_check_and_show
    {|
type key == int

type 'a assoc = Nil | Cons of (key * 'a) * 'a assoc

val rec lookup = fun k -> fun lst ->
  match lst with
  | Nil -> 0
  | Cons (kv, rest) ->
    match kv with
    | (k2, v) -> if k = k2 then v else lookup k rest end
  end
  end
|};
  [%expect
    {|
    Type-checking succeeded
    type key
    type ++'a assoc
    Nil : 'a assoc
    Cons : (key * 'a) * 'a assoc -> 'a assoc
    lookup : int -> int assoc -> int |}]
;;

let%expect_test "type alias binds eagerly" =
  type_check_and_show
    {|
type foo = A | B

type bar == foo

type foo = C | D

val x = (A : bar)
val y = (C : foo)
val _ = (C : bar)
|};
  [%expect {| Type error at line 10, col 8: Type mismatch: Cannot unify foo with foo |}]
;;

let%expect_test "type alias is transparent" =
  type_check_and_show
    {|
type int_pair == int * int

val fst_int = fun (p : int_pair) ->
  match p with
  | (x, _) -> x
  end

val _ = fst_int (1, 2)
|};
  [%expect
    {|
    Type-checking succeeded
    type int_pair
    fst_int : int_pair -> int
    _ : int |}]
;;

let%expect_test "alias unification with expansion" =
  type_check_and_show {|
type t == int

val f = fun (x : t) -> x + 1
|};
  [%expect {|
    Type-checking succeeded
    type t
    f : t -> int |}]
;;

let%expect_test "unify alias with concrete type" =
  type_check_and_show {|
type t == int

val _ = (1 : t)
|};
  [%expect {|
    Type-checking succeeded
    type t
    _ : int |}]
;;

let%expect_test "occurs check through phantom alias succeeds" =
  type_check_and_show
    {|
type 'a phantom == int
type 'a pair = Pair of 'a * 'a phantom

val f x = Pair (x, x)
|};
  [%expect
    {|
    Type-checking succeeded
    type +-'a phantom
    type ++'a pair
    Pair : 'a * 'a phantom -> 'a pair
    f : int -> int pair |}]
;;

let%expect_test "occurs check through nested phantom alias succeeds" =
  type_check_and_show
    {|
type 'a phantom == int
type 'a list = Nil | Cons of 'a * 'a list
type 'a triple = Triple of 'a * 'a list * 'a phantom

val f x = Triple (x, Cons (x, Nil), x)
|};
  [%expect
    {|
    Type-checking succeeded
    type +-'a phantom
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    type ++'a triple
    Triple : 'a * 'a list * 'a phantom -> 'a triple
    f : int -> int triple |}]
;;

(* Generalization with pattern destructuring *)

let%expect_test "pattern destructuring shares generalized variables" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val (a, b) = ((Nil, Nil) : 'a list * 'a list)
val _ = (Cons (5, a), Cons (true, b))
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    a : 'a list
    b : 'a list
    _ : int list * bool list |}]
;;

let%expect_test "top-level pattern destructuring shares generalized variables" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val (a, b) = ((Nil, Nil) : 'a list * 'a list)
val x = Cons (5, a)
val y = Cons (true, b)
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    a : 'a list
    b : 'a list
    x : int list
    y : bool list |}]
;;

let%expect_test "expression-level pattern destructuring shares generalized variables" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val _ =
  let (a, b) = ((Nil, Nil) : 'a list * 'a list) in
  (Cons (5, a), Cons (true, b))
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    _ : int list * bool list |}]
;;

let%expect_test "let expression with non-value pattern destructuring" =
  type_check_and_show
    {|
val id = fun x -> x
val _ =
  let (a, b) = (id id, id id) in
  (a 1, b true)
|};
  [%expect {|
    Type-checking succeeded
    id : 'a -> 'a
    _ : int * bool |}]
;;

(* Identifier tests *)

let%expect_test "underscore in identifier" =
  type_check_and_show {|
val _foo = 42
|};
  [%expect {|
    Type-checking succeeded
    _foo : int |}]
;;

(* Refinement bodies must type-check at [bool] under [v : τ] in scope.
   Phase 4 of the refinement-types plan only checks well-formedness; the
   underlying type is returned unrefined, so these uses behave like the
   base type at inference time. *)

let%expect_test "well-formed refinement on int" =
  type_check_and_show {|
val _ = fun (x : {v : int | v > 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v > 0} -> {v : int | v > 0} |}]
;;

let%expect_test "well-formed refinement with conjunction" =
  type_check_and_show {|
val _ = fun (x : {v : int | v > 0 && v < 10}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v > 0 && v < 10} -> {v : int | v > 0 && v < 10} |}]
;;

let%expect_test "well-formed refinement on bool" =
  type_check_and_show {|
val _ = fun (x : {v : bool | v}) -> x
|};
  [%expect {|
    Type-checking succeeded
    _ : {v : bool | v} -> {v : bool | v} |}]
;;

let%expect_test "well-formed logical equality in refinement" =
  type_check_and_show {|
val _ = fun (x : {v : int | v = 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v = 0} -> {v : int | v = 0} |}]
;;

(* Logical [=] in formulas is polymorphic (unlike the language-level [=]
   which only types at [int]), so equality on booleans is well-formed. *)
let%expect_test "logical equality on bool in refinement" =
  type_check_and_show {|
val _ = fun (x : {v : bool | v = true}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : bool | v = true} -> {v : bool | v = true} |}]
;;

let%expect_test "well-formed refinement inside alias" =
  type_check_and_show {|
type nat == {v : int | v >= 0}
|};
  [%expect {|
    Type-checking succeeded
    type nat |}]
;;

let%expect_test "refinement body not bool is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | v + 1}) -> x
|};
  [%expect
    {|
    Type error at line 2, col 28: Type mismatch: Cannot unify int with bool |}]
;;

let%expect_test "refinement logical equality at mismatched types is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | v = true}) -> x
|};
  [%expect
    {|
    Type error at line 2, col 28: Equality operands have different types: int and bool |}]
;;

let%expect_test "refinement with unbound variable is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | y > 0}) -> x
|};
  [%expect {| Type error at line 2, col 28: Undefined variable: y |}]
;;

(* The remaining expression forms supported in refinement bodies:
   [If], [Tuple], [Con], [Constraint]. *)

let%expect_test "refinement with if expression" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | (if v > 0 then true else false end)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | if v > 0 then true else false end} -> {v : int | if v > 0 then true else false end} |}]
;;

let%expect_test "refinement with if branch mismatch is rejected" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | (if v > 0 then 1 else false end)}) -> x
|};
  [%expect
    {|
    Type error at line 2, col 28: If branches have different types: int and bool |}]
;;

let%expect_test "refinement with tuple equality" =
  type_check_and_show {|
val _ = fun (p : {v : int * int | v = (0, 0)}) -> p
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int * int | v = (0, 0)} -> {v : int * int | v = (0, 0)} |}]
;;

let%expect_test "refinement with constructor equality" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | v = None}) -> o
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : {v : int option | v = None} -> {v : int option | v = None} |}]
;;

let%expect_test "refinement with type-constrained expression" =
  type_check_and_show {|
val _ = fun (x : {v : int | (v : int) > 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v > 0} -> {v : int | v > 0} |}]
;;

let%expect_test "refinement with undefined constructor is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | v = Foo}) -> x
|};
  [%expect {| Type error at line 2, col 32: Undefined constructor: Foo |}]
;;

let%expect_test "refinement with constructor arity mismatch is rejected" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | v = Some}) -> o
|};
  [%expect
    {|
    Type error at line 3, col 39: Constructor Some expects 1 argument but got 0 |}]
;;

let%expect_test "refinement applying non-function is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | v v}) -> x
|};
  [%expect {| Type error at line 2, col 28: Cannot apply non-function type int |}]
;;

(* Formula connectives: disjunction, negation, implication. *)

let%expect_test "refinement with disjunction" =
  type_check_and_show {|
val _ = fun (x : {v : int | v = 0 || v = 1}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v = 0 || v = 1} -> {v : int | v = 0 || v = 1} |}]
;;

let%expect_test "refinement with negation" =
  type_check_and_show {|
val _ = fun (x : {v : int | not v = 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | not v = 0} -> {v : int | not v = 0} |}]
;;

let%expect_test "refinement with implication" =
  type_check_and_show {|
val _ = fun (x : {v : int | v > 0 ==> v >= 1}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v > 0 ==> v >= 1} -> {v : int | v > 0 ==> v >= 1} |}]
;;

(* Refinement bodies support the full surface expression language —
   lambdas, [let], [let rec], and [match] all elaborate just like in
   regular term position. The refinement printer renders them back. *)

let%expect_test "refinement with lambda" =
  type_check_and_show {|
val _ = fun (x : {v : int | (fun y -> y = v) 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | (fun y -> y = v) 0} -> {v : int | (fun y -> y = v) 0} |}]
;;

let%expect_test "refinement with let-binding" =
  type_check_and_show {|
val _ = fun (x : {v : int | (let y = v in y = 0)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | let y = v in y = 0} -> {v : int | let y = v in y = 0} |}]
;;

let%expect_test "refinement with let-rec" =
  type_check_and_show
    {|
val _ = fun (n : {v : int | (let rec f x = if x = 0 then true else f (x - 1) end in f v)}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | let rec f = fun x -> if x = 0 then true else f (x - 1) end in f v} -> {v : int | let rec f = fun x -> if x = 0 then true else f (x - 1) end in f v} |}]
;;

let%expect_test "refinement with let-rec on non-function is rejected" =
  type_check_and_show {|
val _ = fun (x : {v : int | (let rec y = v in y = 0)}) -> x
|};
  [%expect
    {|
    Type error at line 2, col 41: Recursive definitions must be functions |}]
;;

let%expect_test "refinement with match" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | (match v with | None -> true | Some(_) -> false end)}) -> o
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : {v : int option | match v with | None -> true | Some(_) -> false end} -> {v : int option | match v with | None -> true | Some(_) -> false end} |}]
;;

let%expect_test "refinement with non-exhaustive match is rejected" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | (match v with | None -> true end)}) -> o
|};
  [%expect
    {|
    Type error at line 3, col 35: Pattern match is not exhaustive.
    Example value not matched: Some (_) |}]
;;

let%expect_test "refinement match with mismatched pattern type is rejected" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (x : {v : int | (match v with | Some(_) -> true | None -> false end)}) -> x
|};
  [%expect
    {|
    Type error at line 3, col 44: Pattern type 'a option doesn't match scrutinee type int |}]
;;

let%expect_test "refinement match with literal pattern" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | (match v with | 0 -> true | _ -> false end)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | match v with | 0 -> true | _ -> false end} -> {v : int | match v with | 0 -> true | _ -> false end} |}]
;;

let%expect_test "refinement match with tuple pattern" =
  type_check_and_show
    {|
val _ = fun (p : {v : int * int | (match v with | (a, b) -> a = b end)}) -> p
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int * int | match v with | (a, b) -> a = b end} -> {v : int * int | match v with | (a, b) -> a = b end} |}]
;;

let%expect_test "refinement let with non-value RHS does not generalise" =
  type_check_and_show {|
val _ = fun (x : {v : int | (let y = v + 1 in y > 0)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | let y = v + 1 in y > 0} -> {v : int | let y = v + 1 in y > 0} |}]
;;

let%expect_test "refinement let with parameters generalises" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | (let succ y = y + 1 in succ v > 0)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | let succ = fun y -> y + 1 in (succ v) > 0} -> {v : int | let succ = fun y -> y + 1 in (succ v) > 0} |}]
;;

(* Constraint patterns drop their annotation when rendered: the type
   information lives on the [pat_ty] of the surrounding Sem expression
   anyway, and we have no source-level type printer. *)
let%expect_test "refinement lambda with constraint pattern" =
  type_check_and_show {|
val _ = fun (x : {v : int | (fun (y : int) -> y = v) 0}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | (fun y -> y = v) 0} -> {v : int | (fun y -> y = v) 0} |}]
;;

(* Exercise more pattern shapes in lambda and match positions, so the
   pattern printer has each variant covered. *)

let%expect_test "refinement lambda with wildcard, unit, tuple patterns" =
  type_check_and_show
    {|
val _ = fun (x : {v : int * int | (fun _ -> true) v && (fun () -> true) () && (fun (a, b) -> a = b) v}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int * int | (fun _ -> true) v && ((fun () -> true) () && (fun (a, b) -> a = b) v)} -> {v : int * int | (fun _ -> true) v && ((fun () -> true) () && (fun (a, b) -> a = b) v)} |}]
;;

let%expect_test "refinement lambda with single-constructor patterns" =
  type_check_and_show
    {|
type singleton = Only
type 'a wrap = Wrap of 'a
val _ = fun (x : {v : int wrap | (fun (Wrap(y)) -> y = 0) v && (fun Only -> true) Only}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    type singleton
    Only : singleton
    type ++'a wrap
    Wrap : 'a -> 'a wrap
    _ : {v : int wrap | (fun (Wrap(y)) -> y = 0) v && (fun Only -> true) Only} -> {v : int wrap | (fun (Wrap(y)) -> y = 0) v && (fun Only -> true) Only} |}]
;;

let%expect_test "refinement let with non-Var patterns" =
  type_check_and_show
    {|
type 'a wrap = Wrap of 'a
val _ = fun (p : {v : int * int | (let _ = v in let (a, b) = v in let Wrap(c) = Wrap(a) in c = b)}) -> p
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a wrap
    Wrap : 'a -> 'a wrap
    _ : {v : int * int | let _ = v in let (a, b) = v in let Wrap(c) = Wrap(a) in c = b} -> {v : int * int | let _ = v in let (a, b) = v in let Wrap(c) = Wrap(a) in c = b} |}]
;;

let%expect_test "refinement match with undefined pattern constructor is rejected" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | (match v with | UndefinedCon -> true end)}) -> x
|};
  [%expect {|
    Type error at line 2, col 44: Undefined constructor: UndefinedCon |}]
;;

let%expect_test "refinement match pattern with arity mismatch is rejected" =
  type_check_and_show
    {|
type pair = Pair of int * int
val _ = fun (x : {v : pair | (match v with | Pair(a) -> true end)}) -> x
|};
  [%expect
    {|
    Type error at line 3, col 45: Constructor Pair expects 2 arguments but got 1 |}]
;;

let%expect_test "refinement match pattern with arity mismatch (one expected)" =
  type_check_and_show
    {|
type 'a wrap = Wrap of 'a
val _ = fun (x : {v : int wrap | (match v with | Wrap(a, b) -> true end)}) -> x
|};
  [%expect
    {|
    Type error at line 3, col 49: Constructor Wrap expects 1 argument but got 2 |}]
;;

let%expect_test "refinement let with literal unit pattern" =
  type_check_and_show {|
val _ = fun (u : {v : unit | (let () = v in true)}) -> u
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : unit | let () = v in true} -> {v : unit | let () = v in true} |}]
;;

let%expect_test "refinement match with bool, unit, and constraint patterns" =
  type_check_and_show
    {|
val _ = fun (x : {v : bool | (match v with | true -> true | false -> false end)}) -> x
val _ = fun (x : {v : unit | (match v with | () -> true end)}) -> x
val _ = fun (x : {v : int | (match v with | (n : int) -> n = 0 end)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : bool | match v with | true -> true | false -> false end} -> {v : bool | match v with | true -> true | false -> false end}
    _ : {v : unit | match v with | () -> true end} -> {v : unit | match v with | () -> true end}
    _ : {v : int | match v with | n -> n = 0 end} -> {v : int | match v with | n -> n = 0 end} |}]
;;

let%expect_test "refinement with unit literal" =
  type_check_and_show {|
val _ = fun (x : {v : unit | v = ()}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : unit | v = ()} -> {v : unit | v = ()} |}]
;;

let%expect_test "refinement with constructor arguments" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | v = Some(0)}) -> o
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : {v : int option | v = Some(0)} -> {v : int option | v = Some(0)} |}]
;;

let%expect_test "refinement with multi-arg constructor arity mismatch" =
  type_check_and_show
    {|
type pair = Pair of int * int
val _ = fun (p : {v : pair | v = Pair(0)}) -> p
|};
  [%expect
    {|
    Type error at line 3, col 33: Constructor Pair expects 2 arguments but got 1 |}]
;;

let%expect_test "refinement applying function with wrong argument type" =
  type_check_and_show {|
val _ = fun (x : {v : bool -> bool | v 0}) -> x
|};
  [%expect {|
    Type error at line 2, col 37: Type mismatch: Type mismatch |}]
;;

(* Refinements are transparent to type operations: a value of type [τ]
   can be treated as [{v : τ | φ}] and vice versa. These tests exercise
   the unification paths and the pattern-match exhaustivity check on
   refined types. *)

let%expect_test "annotation widens plain value to refined type" =
  type_check_and_show {|
val _ = (42 : {v : int | v > 0})
|};
  [%expect {|
    Type-checking succeeded
    _ : int |}]
;;

let%expect_test "refined value passed to plain-typed function" =
  type_check_and_show
    {|
val succ = fun (x : int) -> x
val _ = fun (n : {v : int | v >= 0}) -> succ n
|};
  [%expect
    {|
    Type-checking succeeded
    succ : int -> int
    _ : {v : int | v >= 0} -> int |}]
;;

let%expect_test "match on scrutinee of refined type" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | v = None}) ->
  match o with | None -> 0 | Some(x) -> x end
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    _ : {v : int option | v = None} -> int |}]
;;

let%expect_test "non-exhaustive match on refined scrutinee" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val _ = fun (o : {v : int option | v = None}) ->
  match o with | None -> 0 end
|};
  [%expect
    {|
    Type error at line 4, col 2: Pattern match is not exhaustive.
    Example value not matched: Some (_) |}]
;;

(* Formulas that exercise the pretty-printer paths: user-defined
   function application in atoms, and formula connectives nested
   inside other connectives. *)

let%expect_test "refinement calling user-defined predicate" =
  type_check_and_show
    {|
val is_pos = fun (x : int) -> true
val _ = fun (n : {v : int | is_pos v}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    is_pos : int -> bool
    _ : {v : int | is_pos v} -> {v : int | is_pos v} |}]
;;

let%expect_test "refinement with multi-argument user function" =
  type_check_and_show
    {|
val add = fun (a : int) -> fun (b : int) -> a + b
val _ = fun (n : {v : int | add v 1 > 0}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    add : int -> int -> int
    _ : {v : int | (add v 1) > 0} -> {v : int | (add v 1) > 0} |}]
;;

let%expect_test "refinement passing tuple to predicate" =
  type_check_and_show
    {|
val pair_ok = fun (p : int * int) -> true
val _ = fun (n : {v : int | pair_ok (v, v)}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    pair_ok : int * int -> bool
    _ : {v : int | pair_ok (v, v)} -> {v : int | pair_ok (v, v)} |}]
;;

let%expect_test "refinement passing nullary constructor to predicate" =
  type_check_and_show
    {|
type 'a option = None | Some of 'a
val is_none = fun (o : int option) -> true
val _ = fun (n : {v : int | is_none None}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a option
    None : 'a option
    Some : 'a -> 'a option
    is_none : int option -> bool
    _ : {v : int | is_none None} -> {v : int | is_none None} |}]
;;

let%expect_test "refinement exercises each arithmetic operator" =
  type_check_and_show
    {|
val _ = fun (x : {v : int | v + 1 > v - 1 && v * 2 >= v / 2}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | (v + 1) > (v - 1) && (v * 2) >= (v / 2)} -> {v : int | (v + 1) > (v - 1) && (v * 2) >= (v / 2)} |}]
;;

let%expect_test "refinement exercises remaining comparison operators" =
  type_check_and_show {|
val _ = fun (x : {v : int | v <= 10 && v <> 5}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | v <= 10 && v <> 5} -> {v : int | v <= 10 && v <> 5} |}]
;;

(* Inside a function-application argument, the formula parser is not
   consulted: [&&] and [||] parse as surface-level [binop_expr]
   operators rather than formula connectives, exercising their
   [is_binop] branches in [Print]. *)
let%expect_test "refinement with expression-level boolean operators" =
  type_check_and_show
    {|
val trivially = fun (b : bool) -> true
val _ = fun (x : {v : int | trivially (v > 0 && v < 10 || v = 0)}) -> x
|};
  [%expect
    {|
    Type-checking succeeded
    trivially : bool -> bool
    _ : {v : int | trivially (((v > 0) && (v < 10)) || (v = 0))} -> {v : int | trivially (((v > 0) && (v < 10)) || (v = 0))} |}]
;;

(* Refinement wrapping a function type, then pattern-matching on the
   refined version via an alias. Exercises alias expansion that copies
   a [Refine] body. *)
let%expect_test "polymorphic refinement alias expanded via unification" =
  type_check_and_show
    {|
type 'a always == {v : 'a | v = v}
val id_always = fun (x : 'a always) -> x
val _ = id_always 42
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a always
    id_always : 'a always -> 'a always
    _ : int always |}]
;;

(* Annotating a fresh variable with a refinement binds the variable to
   the full refined type; [update_level] then walks into the [Refine]
   node. *)
let%expect_test "unification variable bound to refinement type" =
  type_check_and_show {|
val f = fun x -> (x : {v : int | v = 0})
|};
  [%expect
    {|
    Type-checking succeeded
    f : {v : int | v = 0} -> {v : int | v = 0} |}]
;;

let%expect_test "refinement with nested conjunction" =
  type_check_and_show {|
val _ = fun (n : {v : int | not (v = 0) && v > 0}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | (not v = 0) && v > 0} -> {v : int | (not v = 0) && v > 0} |}]
;;

let%expect_test "refinement with implication and disjunction" =
  type_check_and_show
    {|
val _ = fun (n : {v : int | v = 0 || v = 1 ==> not (v = 2)}) -> n
|};
  [%expect
    {|
    Type-checking succeeded
    _ : {v : int | (v = 0 || v = 1) ==> (not v = 2)} -> {v : int | (v = 0 || v = 1) ==> (not v = 2)} |}]
;;

(* Remaining phase-3 surface forms not yet wired up to inference. *)

let%expect_test "dependent arrow rejected by inference" =
  type_check_and_show {|
val _ = fun (f : (x : int) -> int) -> f 0
|};
  [%expect {| Type error at line 0, col 0: Dependent arrow types are not yet supported |}]
;;

let%expect_test "dependent constructor payload rejected by inference" =
  type_check_and_show {|
type t = Pair of (x : int) * int
|};
  [%expect
    {| Type error at line 0, col 0: Dependent constructor payloads are not yet supported |}]
;;

(* Variance inference. The variance of each type parameter is computed
   by a single pass over the type's body and reconciled with any
   declared annotation. The display uses [+] for covariant, [-] for
   contravariant, [*] for bivariant, and nothing for invariant. *)

let%expect_test "variance: phantom alias is bivariant" =
  type_check_and_show "type 'a phantom == int";
  [%expect {|
    Type-checking succeeded
    type +-'a phantom |}]
;;

let%expect_test "variance: covariant container" =
  type_check_and_show "type 'a box = Box of 'a";
  [%expect {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box |}]
;;

let%expect_test "variance: contravariant via function argument" =
  type_check_and_show "type 'a sink = Sink of 'a -> int";
  [%expect
    {|
    Type-checking succeeded
    type -'a sink
    Sink : ('a -> int) -> 'a sink |}]
;;

let%expect_test "variance: invariant from both positions" =
  type_check_and_show "type 'a endo = Endo of 'a -> 'a";
  [%expect
    {|
    Type-checking succeeded
    type 'a endo
    Endo : ('a -> 'a) -> 'a endo |}]
;;

let%expect_test "variance: recursive type stays covariant" =
  type_check_and_show "type 'a list = Nil | Cons of 'a * 'a list";
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list |}]
;;

let%expect_test "variance: multiple parameters with mixed variance" =
  type_check_and_show "type ('a, 'b) f = F of 'a -> 'b";
  [%expect
    {|
    Type-checking succeeded
    type (-'a, ++'b) f
    F : ('a -> 'b) -> ('a, 'b) f |}]
;;

let%expect_test "variance: declared annotation matching inferred" =
  type_check_and_show "type (+'a) box = Box of 'a";
  [%expect {|
    Type-checking succeeded
    type +'a box
    Box : 'a -> 'a box |}]
;;

let%expect_test "variance: alias declaration uses inferred variance" =
  type_check_and_show "type (+'a) phantom == int";
  [%expect {|
    Type-checking succeeded
    type +-'a phantom |}]
;;

let%expect_test "variance: variant tightens bivariant param to covariant" =
  type_check_and_show "type (+'a) phantom_v = P of int";
  [%expect
    {|
    Type-checking succeeded
    type +'a phantom_v
    P : int -> 'a phantom_v |}]
;;

let%expect_test "variance: declared invariant overrides covariant inference" =
  type_check_and_show "type ('a) box = Box of 'a";
  [%expect {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box |}]
;;

let%expect_test "variance: declared covariant rejected when inferred contravariant" =
  type_check_and_show "type (+'a) sink = Sink of 'a -> int";
  [%expect
    {|
    Type error at line 1, col 5: Type sink declares a parameter covariant but it is used contravariant |}]
;;

let%expect_test "variance: declared covariant rejected when inferred invariant" =
  type_check_and_show "type (+'a) endo = Endo of 'a -> 'a";
  [%expect
    {|
    Type error at line 1, col 5: Type endo declares a parameter covariant but it is used invariant |}]
;;

let%expect_test "variance: declared contravariant accepted on bivariant phantom" =
  type_check_and_show "type (-'a) phantom == int";
  [%expect {|
    Type-checking succeeded
    type +-'a phantom |}]
;;

let%expect_test "variance: explicit bivariant annotation parses" =
  type_check_and_show "type (+-'a) phantom == int";
  [%expect {|
    Type-checking succeeded
    type +-'a phantom |}]
;;

let%expect_test "variance: explicit bivariant via -+ form" =
  type_check_and_show "type (-+'a) phantom == int";
  [%expect {|
    Type-checking succeeded
    type +-'a phantom |}]
;;

let%expect_test "variance: explicit bivariant rejected on covariant container" =
  type_check_and_show "type (+-'a) box = Box of 'a";
  [%expect
    {|
    Type error at line 1, col 5: Type box declares a parameter bivariant but it is used strictly covariant |}]
;;

let%expect_test "variance: declared strictly covariant matching inferred" =
  type_check_and_show "type (++'a) box = Box of 'a";
  [%expect {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box |}]
;;

let%expect_test "variance: declared strictly covariant rejected on merely covariant param"
  =
  type_check_and_show "type (++'a) cps = K of ('a -> int) -> int";
  [%expect
    {|
    Type error at line 1, col 5: Type cps declares a parameter strictly covariant but it is used covariant |}]
;;

(* Variance flows through type aliases and through nested type
   applications. *)
let%expect_test "variance: covariance flows through covariant alias" =
  type_check_and_show {|
type 'a box = Box of 'a
type 'a wrapped == 'a box
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box
    type ++'a wrapped |}]
;;

let%expect_test "variance: contravariance flips through nested arrows" =
  type_check_and_show "type 'a t = T of ('a -> int) -> int";
  [%expect
    {|
    Type-checking succeeded
    type +'a t
    T : (('a -> int) -> int) -> 'a t |}]
;;

(* Recursive occurrences of a type in its own declaration must be
   strictly positive: never under an arrow's domain (even behind a
   double negation) and only inside strictly covariant constructor
   parameters. They must also be regular: applied to exactly the
   declared parameters, in order. *)
let%expect_test "positivity: contravariant recursion rejected" =
  type_check_and_show "type t = C of t -> int";
  [%expect
    {| Type error at line 1, col 5: Type t is used recursively in a contravariant position |}]
;;

let%expect_test "positivity: doubly-negated recursion rejected (not strictly positive)" =
  type_check_and_show "type t = C of (t -> int) -> int";
  [%expect
    {| Type error at line 1, col 5: Type t is used recursively in a non-strictly-positive position |}]
;;

let%expect_test "positivity: recursion through covariant but non-strict parameter \
                 rejected"
  =
  type_check_and_show {|
type 'a cps = K of ('a -> int) -> int
type t = C of t cps
|};
  [%expect
    {| Type error at line 3, col 5: Type t is used recursively in a non-strictly-positive position |}]
;;

let%expect_test "positivity: recursion in arrow codomain accepted" =
  type_check_and_show "type t = A | C of int -> t";
  [%expect {|
    Type-checking succeeded
    type t
    A : t
    C : (int -> t) -> t |}]
;;

let%expect_test "positivity: recursion through invariant parameter rejected" =
  type_check_and_show {|
type 'a endo = Endo of 'a -> 'a
type t = C of t endo
|};
  [%expect
    {| Type error at line 3, col 5: Type t is used recursively in an invariant position |}]
;;

let%expect_test "positivity: recursion through contravariant alias rejected" =
  type_check_and_show {|
type 'a sink == 'a -> int
type t = C of t sink
|};
  [%expect
    {| Type error at line 3, col 5: Type t is used recursively in a contravariant position |}]
;;

let%expect_test "positivity: recursion through covariant parameter accepted" =
  type_check_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list
type 'a rose = Node of 'a * ('a rose) list
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a list
    Nil : 'a list
    Cons : 'a * 'a list -> 'a list
    type ++'a rose
    Node : 'a * 'a rose list -> 'a rose |}]
;;

let%expect_test "positivity: recursion through bivariant parameter accepted" =
  type_check_and_show {|
type 'a phantom == int
type t = C of t phantom
|};
  [%expect
    {|
    Type-checking succeeded
    type +-'a phantom
    type t
    C : t phantom -> t |}]
;;

let%expect_test "positivity: recursive occurrence under a refinement" =
  type_check_and_show "type t = C of {v : t | true}";
  [%expect {|
    Type-checking succeeded
    type t
    C : {v : t | true} -> t |}]
;;

let%expect_test "regularity: parameter-permuting recursion rejected" =
  type_check_and_show "type ('a, 'b) t = A of 'a * (('b, 'a) t)";
  [%expect
    {| Type error at line 1, col 5: Type t is used recursively with different parameters |}]
;;

let%expect_test "regularity: recursion at a nested instantiation rejected" =
  type_check_and_show "type 'a t = A | B of (('a * 'a) t)";
  [%expect
    {| Type error at line 1, col 5: Type t is used recursively with different parameters |}]
;;

let%expect_test "regularity: recursion at a concrete instantiation rejected" =
  type_check_and_show "type 'a t = A | B of (int t)";
  [%expect
    {| Type error at line 1, col 5: Type t is used recursively with different parameters |}]
;;

let%expect_test "regularity: irregular recursion rejected even at bivariant positions" =
  type_check_and_show {|
type 'a phantom == int
type 'a t = A | B of ((int t) phantom)
|};
  [%expect
    {| Type error at line 3, col 5: Type t is used recursively with different parameters |}]
;;

let%expect_test "regularity: regular multi-parameter recursion accepted" =
  type_check_and_show "type ('a, 'b) t = A | B of 'a * 'b * (('a, 'b) t)";
  [%expect
    {|
    Type-checking succeeded
    type (++'a, ++'b) t
    A : ('a, 'b) t
    B : 'a * 'b * ('a, 'b) t -> ('a, 'b) t |}]
;;

(* A declared [+] annotation means plain covariance — the exported
   interface deliberately hides the inferred strict covariance — so
   recursion through the annotated parameter is rejected. Declaring
   [++] keeps the strictness. *)
let%expect_test "positivity: declared covariance hides strictness" =
  type_check_and_show {|
type (+'a) box = Box of 'a
type t = C of t box
|};
  [%expect
    {| Type error at line 3, col 5: Type t is used recursively in a non-strictly-positive position |}]
;;

let%expect_test "positivity: recursion through declared strictly covariant parameter" =
  type_check_and_show {|
type (++'a) box = Box of 'a
type t = C of t box
|};
  [%expect
    {|
    Type-checking succeeded
    type ++'a box
    Box : 'a -> 'a box
    type t
    C : t box -> t |}]
;;
