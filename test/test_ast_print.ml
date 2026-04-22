(* Surface-syntax pretty-printer tests.

   Each test parses a fragment and then re-prints it through
   [Ast_print], checking the output is a reasonable rendering of the
   source. The tests are grouped by printer path (types, patterns,
   expressions, declarations). *)

open Rox

let parse_program str = Parser.program Lexer.token (Lexing.from_string str)

let parse_type_expr str =
  match parse_program ("val _ = (() : " ^ str ^ ")") with
  | [ Ast.Val
        { value =
            (Bind { body = { value = Constraint (_, t); _ }; _ } : Ast.val_decl)
        ; _
        }
    ] -> t
  | _ -> assert false
;;

let print_type_expr str =
  print_endline (Ast_print.string_of_type_expr (parse_type_expr str))
;;

let parse_expr str =
  match parse_program ("val _ = " ^ str) with
  | [ Ast.Val
        { value = (Bind { body = { value = e; _ }; _ } : Ast.val_decl); _ }
    ] -> e
  | _ -> assert false
;;

let print_expr str = print_endline (Ast_print.string_of_expr (parse_expr str))

let parse_pattern str =
  match parse_program ("val _ = fun " ^ str ^ " -> ()") with
  | [ Ast.Val
        { value =
            (Bind { body = { value = Fun (p, _); _ }; _ } : Ast.val_decl)
        ; _
        }
    ] -> p.value
  | _ -> assert false
;;

let print_pattern str = print_endline (Ast_print.string_of_pattern (parse_pattern str))

let parse_type_decl str =
  let prog = Parser.program Lexer.token (Lexing.from_string ("type " ^ str)) in
  match prog with
  | [ Ast.Type td ] -> td.value
  | _ -> assert false
;;

let print_type_decl str =
  print_endline (Ast_print.string_of_type_decl (parse_type_decl str))
;;

(* Literal forms *)
let%expect_test "literals" =
  print_expr "42";
  [%expect {| 42 |}];
  print_expr "true";
  [%expect {| true |}];
  print_expr "false";
  [%expect {| false |}];
  print_expr "()";
  [%expect {| () |}]
;;

(* Pattern forms *)
let%expect_test "pattern forms" =
  print_pattern "x";
  [%expect {| x |}];
  print_pattern "_";
  [%expect {| _ |}];
  print_pattern "42";
  [%expect {| 42 |}];
  print_pattern "true";
  [%expect {| true |}];
  print_pattern "()";
  [%expect {| () |}];
  print_pattern "None";
  [%expect {| None |}];
  print_pattern "Some (x)";
  [%expect {| Some (x) |}];
  print_pattern "(x, y)";
  [%expect {| (x, y) |}];
  print_pattern "(x : int)";
  [%expect {| (x : int) |}]
;;

(* Expression forms — each path in the printer *)
let%expect_test "variable and application" =
  print_expr "x";
  [%expect {| x |}];
  print_expr "f x";
  [%expect {| f x |}];
  print_expr "f x y";
  [%expect {| f x y |}]
;;

let%expect_test "constructor expressions" =
  print_expr "None";
  [%expect {| None |}];
  print_expr "Some (1)";
  [%expect {| Some (1) |}];
  print_expr "Cons (1, Nil)";
  [%expect {| Cons (1, Nil) |}]
;;

let%expect_test "lambda" =
  print_expr "fun x -> x";
  [%expect {| fun x -> x |}];
  print_expr "fun x -> fun y -> x";
  [%expect {| fun x -> fun y -> x |}]
;;

let%expect_test "tuple expression" =
  print_expr "(1, 2, 3)";
  [%expect {| (1, 2, 3) |}]
;;

let%expect_test "let binding" =
  print_expr "let x = 1 in x";
  [%expect {| let x = 1 in x |}];
  print_expr "let f x y = x in f";
  [%expect {| let f x y = x in f |}]
;;

let%expect_test "let rec" =
  print_expr "let rec f = fun x -> x in f";
  [%expect {| let rec f = fun x -> x in f |}];
  print_expr "let rec f x = x in f";
  [%expect {| let rec f x = x in f |}]
;;

let%expect_test "if expression" =
  print_expr "if true then 1 else 0 end";
  [%expect {| if true then 1 else 0 end |}]
;;

let%expect_test "match expression" =
  print_expr "match x with | 0 -> true | _ -> false end";
  [%expect {| match x with | 0 -> true | _ -> false end |}]
;;

let%expect_test "type annotation on expression" =
  print_expr "(1 : int)";
  [%expect {| (1 : int) |}]
;;

let%expect_test "binary operators render with proper precedence" =
  print_expr "1 + 2 * 3";
  [%expect {| 1 + 2 * 3 |}];
  print_expr "(1 + 2) * 3";
  [%expect {| (1 + 2) * 3 |}];
  print_expr "a = b && c < d";
  [%expect {| a = b && c < d |}];
  print_expr "a || b && c";
  [%expect {| a || b && c |}];
  print_expr "a <> b";
  [%expect {| a <> b |}];
  print_expr "a <= b";
  [%expect {| a <= b |}];
  print_expr "a >= b";
  [%expect {| a >= b |}];
  print_expr "a - b";
  [%expect {| a - b |}];
  print_expr "a / b";
  [%expect {| a / b |}]
;;

let%expect_test "unary minus desugars to 0 - e" =
  (* The parser desugars [- e] to [0 - e], so the printer recovers the
     binary-subtraction form rather than the surface unary minus. *)
  print_expr "0 - x";
  [%expect {| 0 - x |}];
  print_expr "-x";
  [%expect {| 0 - x |}];
  print_expr "- (x + 1)";
  [%expect {| 0 - (x + 1) |}]
;;

(* Type expression forms *)
let%expect_test "simple type expressions" =
  print_type_expr "int";
  [%expect {| int |}];
  print_type_expr "'a";
  [%expect {| 'a |}];
  print_type_expr "'a list";
  [%expect {| 'a list |}];
  print_type_expr "('a, 'b) result";
  [%expect {| ('a, 'b) result |}]
;;

let%expect_test "arrow types" =
  print_type_expr "int -> bool";
  [%expect {| int -> bool |}];
  print_type_expr "int -> bool -> unit";
  [%expect {| int -> bool -> unit |}];
  print_type_expr "(int -> bool) -> unit";
  [%expect {| (int -> bool) -> unit |}]
;;

let%expect_test "tuple types" =
  print_type_expr "int * bool";
  [%expect {| int * bool |}];
  print_type_expr "int * bool * unit";
  [%expect {| int * bool * unit |}];
  print_type_expr "(int * bool) -> unit";
  [%expect {| int * bool -> unit |}];
  print_type_expr "int -> (bool * unit)";
  [%expect {| int -> bool * unit |}]
;;

let%expect_test "tuple-of-arrows needs parens" =
  print_type_expr "(int -> int) * bool";
  [%expect {| (int -> int) * bool |}]
;;

let%expect_test "tuple application parenthesizes arrow args" =
  print_type_expr "(int -> int) list";
  [%expect {| (int -> int) list |}]
;;

let%expect_test "refinement types" =
  print_type_expr "{v : int | v > 0}";
  [%expect {| {v : int | v > 0} |}];
  print_type_expr "{v : int | v > 0} list";
  [%expect {| {v : int | v > 0} list |}]
;;

(* Formula forms inside refinements *)
let%expect_test "formula: bool atom" =
  print_type_expr "{v : bool | v}";
  [%expect {| {v : bool | v} |}]
;;

let%expect_test "formula: logical equality" =
  print_type_expr "{v : int | v = 0}";
  [%expect {| {v : int | v = 0} |}];
  (* Polymorphic logical = is permitted at any type at the formula
     level, distinct from the int-only language = operator. *)
  print_type_expr "{v : bool | v = true}";
  [%expect {| {v : bool | v = true} |}]
;;

let%expect_test "formula: conjunction" =
  print_type_expr "{v : int | v > 0 && v < 10}";
  [%expect {| {v : int | v > 0 && v < 10} |}]
;;

let%expect_test "formula: disjunction" =
  print_type_expr "{v : int | v = 0 || v = 1}";
  [%expect {| {v : int | v = 0 || v = 1} |}]
;;

let%expect_test "formula: negation" =
  print_type_expr "{v : int | not v > 0}";
  [%expect {| {v : int | not v > 0} |}]
;;

let%expect_test "formula: implication" =
  print_type_expr "{v : int | v > 0 ==> v >= 1}";
  [%expect {| {v : int | v > 0 ==> v >= 1} |}]
;;

let%expect_test "formula: precedence" =
  (* ==> binds weaker than || which binds weaker than && which binds
     weaker than not, so these should round-trip without extra parens. *)
  print_type_expr "{v : int | v > 0 && v < 10 || v = 100 ==> v >= 0}";
  [%expect {| {v : int | v > 0 && v < 10 || v = 100 ==> v >= 0} |}]
;;

let%expect_test "formula: all connectives together" =
  print_type_expr "{v : int | not v < 0 && v = 0 ==> v >= 0}";
  [%expect {| {v : int | not v < 0 && v = 0 ==> v >= 0} |}]
;;

let%expect_test "string_of_formula directly renders a formula" =
  let parse_refinement_body str =
    match parse_type_expr ("{v : int | " ^ str ^ "}") with
    | Ast.Refine (_, _, f) -> f.value
    | _ -> assert false
  in
  print_endline (Ast_print.string_of_formula (parse_refinement_body "v = 0 && v > 0"));
  [%expect {| v = 0 && v > 0 |}]
;;

let%expect_test "dependent arrows" =
  print_type_expr "(x : int) -> int";
  [%expect {| (x : int) -> int |}];
  print_type_expr "(x : int) -> (y : int) -> int";
  [%expect {| (x : int) -> (y : int) -> int |}];
  print_type_expr "((x : int) -> int) -> unit";
  [%expect {| ((x : int) -> int) -> unit |}]
;;

(* Type declarations *)
let%expect_test "variant declaration" =
  print_type_decl "color = Red | Green | Blue";
  [%expect {| color = Red | Green | Blue |}]
;;

let%expect_test "parameterised variant" =
  print_type_decl "'a option = None | Some of 'a";
  [%expect {| 'a option = None | Some of 'a |}];
  print_type_decl "('a, 'b) either = Left of 'a | Right of 'b";
  [%expect {| ('a, 'b) either = Left of 'a | Right of 'b |}]
;;

let%expect_test "type alias declaration" =
  print_type_decl "name == int";
  [%expect {| name == int |}];
  print_type_decl "'a box == 'a list";
  [%expect {| 'a box == 'a list |}]
;;

let%expect_test "variance annotations in declarations" =
  print_type_decl "(+'a) box = Box of 'a";
  [%expect {| +'a box = Box of 'a |}];
  print_type_decl "(-'a) sink == 'a -> unit";
  [%expect {| -'a sink == 'a -> unit |}];
  print_type_decl "(-'a, +'b) fn = Fn of 'a -> 'b";
  [%expect {| (-'a, +'b) fn = Fn of 'a -> 'b |}]
;;

let%expect_test "dependent constructor payloads" =
  print_type_decl "t = Pair of (x : int) * int";
  [%expect {| t = Pair of (x : int) * int |}];
  print_type_decl "t = C of (x : int) * (y : int) * int";
  [%expect {| t = C of (x : int) * (y : int) * int |}];
  print_type_decl "t = C of (n : int)";
  [%expect {| t = C of (n : int) |}]
;;

(* A programmatically-built AST can put a [Tuple] directly at the top of
   a con_component; the parser cannot. The printer has to parenthesise
   it so the payload-level [*] separator stays unambiguous. *)
let%expect_test "defensive parens around tuple in con component" =
  let td : Ast.type_decl =
    { name = "t"
    ; params = []
    ; kind =
        Variant
          [ { name = "C"
            ; arg = [ { name = None; ty = Tuple [ Var "'a"; Var "'b" ] } ]
            }
          ]
    }
  in
  print_endline (Ast_print.string_of_type_decl td);
  [%expect {| t = C of ('a * 'b) |}]
;;
