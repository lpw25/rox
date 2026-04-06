(*Comprehensive parser tests using expect tests *)

open Rox

(*Helper to parse a string and show the AST *)
let parse_and_show str =
  try
    let lexbuf = Lexing.from_string str in
    let program = Parser.program Lexer.token lexbuf in
    print_endline (Ast.show_program program)
  with
  | Parser.Error ->
    let pos = Lexing.lexeme_start_p (Lexing.from_string str) in
    Printf.printf
      "Parse error at line %d, column %d\n"
      pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol)
  | Lexer.Lexer_error msg -> Printf.printf "Lexer error: %s\n" msg
;;

(*Test literals *)
let%expect_test "integer literal" =
  parse_and_show "val _ = 42";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Lit (Int 42)))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 10)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 10) (filename "")))))) |}]
;;

let%expect_test "boolean literals" =
  parse_and_show "val _ = true";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Lit (Bool true)))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 12) (filename "")))))) |}];
  parse_and_show "val _ = false";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Lit (Bool false)))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}]
;;

let%expect_test "unit literal" =
  parse_and_show "val _ = ()";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Lit Unit))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 10)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 10) (filename "")))))) |}]
;;

(*Test variables *)
let%expect_test "variable reference" =
  parse_and_show "val _ = x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Var x))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 9) (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 9) (filename "")))))) |}]
;;

(*Test function application *)
let%expect_test "simple application" =
  parse_and_show "val _ = f x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value (Var f))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                (filename ""))))
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 11) (filename "")))))) |}]
;;

let%expect_test "multiple application" =
  parse_and_show "val _ = f x y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var f))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}]
;;

let%expect_test "application with parentheses" =
  parse_and_show "val _ = f (g x)";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value (Var f))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                (filename ""))))
             ((value
               (App
                ((value (Var g))
                 (loc
                  ((line_start 1) (col_start 11) (line_end 1) (col_end 12)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 10) (line_end 1) (col_end 15)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 15)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 15) (filename "")))))) |}]
;;

(*Test lambda expressions *)
let%expect_test "simple lambda" =
  parse_and_show "val _ = fun x -> x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 17) (line_end 1) (col_end 18)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 12) (line_end 1) (col_end 18)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 18) (filename "")))))) |}]
;;

let%expect_test "curried lambda" =
  parse_and_show "val _ = fun x -> fun y -> x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))
             ((value
               (Fun
                ((value (Var y))
                 (loc
                  ((line_start 1) (col_start 21) (line_end 1) (col_end 22)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 26) (line_end 1) (col_end 27)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 21) (line_end 1) (col_end 27)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 12) (line_end 1) (col_end 27)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 27) (filename "")))))) |}]
;;

let%expect_test "lambda with tuple pattern" =
  parse_and_show "val _ = fun (x, y) -> x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value
               (Tuple
                (((value (Var x))
                  (loc
                   ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                    (filename ""))))
                 ((value (Var y))
                  (loc
                   ((line_start 1) (col_start 16) (line_end 1) (col_end 17)
                    (filename "")))))))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 18)
                (filename ""))))
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 22) (line_end 1) (col_end 23)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 12) (line_end 1) (col_end 23)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 23) (filename "")))))) |}]
;;

(*Test let bindings *)
let%expect_test "simple let" =
  parse_and_show "val _ = let x = 42 in x";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Let
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))
             ()
             ((value (Lit (Int 42)))
              (loc
               ((line_start 1) (col_start 16) (line_end 1) (col_end 18)
                (filename ""))))
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 22) (line_end 1) (col_end 23)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 23)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 23) (filename "")))))) |}]
;;

let%expect_test "let with function" =
  parse_and_show "val _ = let id = fun x -> x in id 42";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Let
             ((value (Var id))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 14)
                (filename ""))))
             ()
             ((value
               (Fun
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 21) (line_end 1) (col_end 22)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 26) (line_end 1) (col_end 27)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 21) (line_end 1) (col_end 27)
                (filename ""))))
             ((value
               (App
                ((value (Var id))
                 (loc
                  ((line_start 1) (col_start 31) (line_end 1) (col_end 33)
                   (filename ""))))
                ((value (Lit (Int 42)))
                 (loc
                  ((line_start 1) (col_start 34) (line_end 1) (col_end 36)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 31) (line_end 1) (col_end 36)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 36)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 36) (filename "")))))) |}]
;;

let%expect_test "recursive let" =
  parse_and_show
    "val _ = let rec fact = fun n -> if n = 0 then 1 else n * fact (n - 1) end in fact 5";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Let_rec fact ()
             ((value
               (Fun
                ((value (Var n))
                 (loc
                  ((line_start 1) (col_start 27) (line_end 1) (col_end 28)
                   (filename ""))))
                ((value
                  (If
                   ((value
                     (App
                      ((value
                        (App
                         ((value (Var =))
                          (loc
                           ((line_start 1) (col_start 37) (line_end 1)
                            (col_end 38) (filename ""))))
                         ((value (Var n))
                          (loc
                           ((line_start 1) (col_start 35) (line_end 1)
                            (col_end 36) (filename ""))))))
                       (loc
                        ((line_start 1) (col_start 35) (line_end 1) (col_end 38)
                         (filename ""))))
                      ((value (Lit (Int 0)))
                       (loc
                        ((line_start 1) (col_start 39) (line_end 1) (col_end 40)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 35) (line_end 1) (col_end 40)
                      (filename ""))))
                   ((value (Lit (Int 1)))
                    (loc
                     ((line_start 1) (col_start 46) (line_end 1) (col_end 47)
                      (filename ""))))
                   ((value
                     (App
                      ((value
                        (App
                         ((value (Var *))
                          (loc
                           ((line_start 1) (col_start 55) (line_end 1)
                            (col_end 56) (filename ""))))
                         ((value (Var n))
                          (loc
                           ((line_start 1) (col_start 53) (line_end 1)
                            (col_end 54) (filename ""))))))
                       (loc
                        ((line_start 1) (col_start 53) (line_end 1) (col_end 56)
                         (filename ""))))
                      ((value
                        (App
                         ((value (Var fact))
                          (loc
                           ((line_start 1) (col_start 57) (line_end 1)
                            (col_end 61) (filename ""))))
                         ((value
                           (App
                            ((value
                              (App
                               ((value (Var -))
                                (loc
                                 ((line_start 1) (col_start 65) (line_end 1)
                                  (col_end 66) (filename ""))))
                               ((value (Var n))
                                (loc
                                 ((line_start 1) (col_start 63) (line_end 1)
                                  (col_end 64) (filename ""))))))
                             (loc
                              ((line_start 1) (col_start 63) (line_end 1)
                               (col_end 66) (filename ""))))
                            ((value (Lit (Int 1)))
                             (loc
                              ((line_start 1) (col_start 67) (line_end 1)
                               (col_end 68) (filename ""))))))
                          (loc
                           ((line_start 1) (col_start 62) (line_end 1)
                            (col_end 69) (filename ""))))))
                       (loc
                        ((line_start 1) (col_start 57) (line_end 1) (col_end 69)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 53) (line_end 1) (col_end 69)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 32) (line_end 1) (col_end 73)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 27) (line_end 1) (col_end 73)
                (filename ""))))
             ((value
               (App
                ((value (Var fact))
                 (loc
                  ((line_start 1) (col_start 77) (line_end 1) (col_end 81)
                   (filename ""))))
                ((value (Lit (Int 5)))
                 (loc
                  ((line_start 1) (col_start 82) (line_end 1) (col_end 83)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 77) (line_end 1) (col_end 83)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 83)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 83) (filename "")))))) |}]
;;

(*Test tuples *)
let%expect_test "pair" =
  parse_and_show "val _ = (1, 2)";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Tuple
             (((value (Lit (Int 1)))
               (loc
                ((line_start 1) (col_start 9) (line_end 1) (col_end 10)
                 (filename ""))))
              ((value (Lit (Int 2)))
               (loc
                ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                 (filename "")))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 14)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 14) (filename "")))))) |}]
;;

let%expect_test "triple" =
  parse_and_show "val _ = (1, 2, 3)";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Tuple
             (((value (Lit (Int 1)))
               (loc
                ((line_start 1) (col_start 9) (line_end 1) (col_end 10)
                 (filename ""))))
              ((value (Lit (Int 2)))
               (loc
                ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                 (filename ""))))
              ((value (Lit (Int 3)))
               (loc
                ((line_start 1) (col_start 15) (line_end 1) (col_end 16)
                 (filename "")))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 17)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 17) (filename "")))))) |}]
;;

let%expect_test "nested tuples" =
  parse_and_show "val _ = ((1, 2), (3, 4))";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Tuple
             (((value
                (Tuple
                 (((value (Lit (Int 1)))
                   (loc
                    ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                     (filename ""))))
                  ((value (Lit (Int 2)))
                   (loc
                    ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                     (filename "")))))))
               (loc
                ((line_start 1) (col_start 9) (line_end 1) (col_end 15)
                 (filename ""))))
              ((value
                (Tuple
                 (((value (Lit (Int 3)))
                   (loc
                    ((line_start 1) (col_start 18) (line_end 1) (col_end 19)
                     (filename ""))))
                  ((value (Lit (Int 4)))
                   (loc
                    ((line_start 1) (col_start 21) (line_end 1) (col_end 22)
                     (filename "")))))))
               (loc
                ((line_start 1) (col_start 17) (line_end 1) (col_end 23)
                 (filename "")))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 24)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 24) (filename "")))))) |}]
;;

(*Test constructors *)
let%expect_test "nullary constructor" =
  parse_and_show "val _ = None";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Con None ()))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 12) (filename "")))))) |}]
;;

let%expect_test "constructor with argument" =
  parse_and_show "val _ = Some 42";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value (Con Some ()))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value (Lit (Int 42)))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 15)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 15)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 15) (filename "")))))) |}]
;;

let%expect_test "constructor application chain" =
  parse_and_show "val _ = Cons (1, Cons (2, Nil))";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value (Con Cons ()))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value
               (Tuple
                (((value (Lit (Int 1)))
                  (loc
                   ((line_start 1) (col_start 14) (line_end 1) (col_end 15)
                    (filename ""))))
                 ((value
                   (App
                    ((value (Con Cons ()))
                     (loc
                      ((line_start 1) (col_start 17) (line_end 1) (col_end 21)
                       (filename ""))))
                    ((value
                      (Tuple
                       (((value (Lit (Int 2)))
                         (loc
                          ((line_start 1) (col_start 23) (line_end 1)
                           (col_end 24) (filename ""))))
                        ((value (Con Nil ()))
                         (loc
                          ((line_start 1) (col_start 26) (line_end 1)
                           (col_end 29) (filename "")))))))
                     (loc
                      ((line_start 1) (col_start 22) (line_end 1) (col_end 30)
                       (filename ""))))))
                  (loc
                   ((line_start 1) (col_start 17) (line_end 1) (col_end 30)
                    (filename "")))))))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 31)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 31)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 31) (filename "")))))) |}]
;;

(*Test conditionals *)
let%expect_test "if expression" =
  parse_and_show "val _ = if true then 1 else 0 end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (If
             ((value (Lit (Bool true)))
              (loc
               ((line_start 1) (col_start 11) (line_end 1) (col_end 15)
                (filename ""))))
             ((value (Lit (Int 1)))
              (loc
               ((line_start 1) (col_start 21) (line_end 1) (col_end 22)
                (filename ""))))
             ((value (Lit (Int 0)))
              (loc
               ((line_start 1) (col_start 28) (line_end 1) (col_end 29)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 33)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 33) (filename "")))))) |}]
;;

let%expect_test "nested if" =
  parse_and_show "val _ = if x then if y then 1 else 2 end else 3 end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (If
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 11) (line_end 1) (col_end 12)
                (filename ""))))
             ((value
               (If
                ((value (Var y))
                 (loc
                  ((line_start 1) (col_start 21) (line_end 1) (col_end 22)
                   (filename ""))))
                ((value (Lit (Int 1)))
                 (loc
                  ((line_start 1) (col_start 28) (line_end 1) (col_end 29)
                   (filename ""))))
                ((value (Lit (Int 2)))
                 (loc
                  ((line_start 1) (col_start 35) (line_end 1) (col_end 36)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 18) (line_end 1) (col_end 40)
                (filename ""))))
             ((value (Lit (Int 3)))
              (loc
               ((line_start 1) (col_start 46) (line_end 1) (col_end 47)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 51)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 51) (filename "")))))) |}]
;;

(*Test pattern matching *)
let%expect_test "simple match" =
  parse_and_show "val _ = match x with | None -> 0 | Some y -> y end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Match
             ((value (Var x))
              (loc
               ((line_start 1) (col_start 14) (line_end 1) (col_end 15)
                (filename ""))))
             ((((value (Con None ()))
                (loc
                 ((line_start 1) (col_start 23) (line_end 1) (col_end 27)
                  (filename ""))))
               ((value (Lit (Int 0)))
                (loc
                 ((line_start 1) (col_start 31) (line_end 1) (col_end 32)
                  (filename "")))))
              (((value
                 (Con Some
                  (((value (Var y))
                    (loc
                     ((line_start 1) (col_start 40) (line_end 1) (col_end 41)
                      (filename "")))))))
                (loc
                 ((line_start 1) (col_start 35) (line_end 1) (col_end 41)
                  (filename ""))))
               ((value (Var y))
                (loc
                 ((line_start 1) (col_start 45) (line_end 1) (col_end 46)
                  (filename ""))))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 50)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 50) (filename "")))))) |}]
;;

let%expect_test "match on tuple" =
  parse_and_show "val _ = match pair with | (x, y) -> x + y end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Match
             ((value (Var pair))
              (loc
               ((line_start 1) (col_start 14) (line_end 1) (col_end 18)
                (filename ""))))
             ((((value
                 (Tuple
                  (((value (Var x))
                    (loc
                     ((line_start 1) (col_start 27) (line_end 1) (col_end 28)
                      (filename ""))))
                   ((value (Var y))
                    (loc
                     ((line_start 1) (col_start 30) (line_end 1) (col_end 31)
                      (filename "")))))))
                (loc
                 ((line_start 1) (col_start 26) (line_end 1) (col_end 32)
                  (filename ""))))
               ((value
                 (App
                  ((value
                    (App
                     ((value (Var +))
                      (loc
                       ((line_start 1) (col_start 38) (line_end 1) (col_end 39)
                        (filename ""))))
                     ((value (Var x))
                      (loc
                       ((line_start 1) (col_start 36) (line_end 1) (col_end 37)
                        (filename ""))))))
                   (loc
                    ((line_start 1) (col_start 36) (line_end 1) (col_end 39)
                     (filename ""))))
                  ((value (Var y))
                   (loc
                    ((line_start 1) (col_start 40) (line_end 1) (col_end 41)
                     (filename ""))))))
                (loc
                 ((line_start 1) (col_start 36) (line_end 1) (col_end 41)
                  (filename ""))))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 45)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 45) (filename "")))))) |}]
;;

let%expect_test "match on literal" =
  parse_and_show "val _ = match n with | 0 -> true | _ -> false end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Match
             ((value (Var n))
              (loc
               ((line_start 1) (col_start 14) (line_end 1) (col_end 15)
                (filename ""))))
             ((((value (Lit (Int 0)))
                (loc
                 ((line_start 1) (col_start 23) (line_end 1) (col_end 24)
                  (filename ""))))
               ((value (Lit (Bool true)))
                (loc
                 ((line_start 1) (col_start 28) (line_end 1) (col_end 32)
                  (filename "")))))
              (((value Any)
                (loc
                 ((line_start 1) (col_start 35) (line_end 1) (col_end 36)
                  (filename ""))))
               ((value (Lit (Bool false)))
                (loc
                 ((line_start 1) (col_start 40) (line_end 1) (col_end 45)
                  (filename ""))))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 49)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 49) (filename "")))))) |}]
;;

(*Test binary operators *)
let%expect_test "arithmetic operators" =
  parse_and_show "val _ = 1 + 2";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var +))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Lit (Int 1)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Lit (Int 2)))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = 3 - 4";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var -))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Lit (Int 3)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Lit (Int 4)))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = 5 * 6";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var *))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Lit (Int 5)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Lit (Int 6)))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = 7 / 8";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var /))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Lit (Int 7)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Lit (Int 8)))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}]
;;

let%expect_test "comparison operators" =
  parse_and_show "val _ = x = y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var =))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = x <> y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var <>))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 12)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 14)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 14) (filename "")))))) |}];
  parse_and_show "val _ = x < y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var <))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = x <= y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var <=))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 12)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 14)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 14) (filename "")))))) |}];
  parse_and_show "val _ = x > y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var >))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 13) (filename "")))))) |}];
  parse_and_show "val _ = x >= y";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var >=))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 12)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value (Var y))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 14)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 14) (filename "")))))) |}]
;;

let%expect_test "logical operators" =
  parse_and_show "val _ = true && false";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var &&))
                 (loc
                  ((line_start 1) (col_start 13) (line_end 1) (col_end 15)
                   (filename ""))))
                ((value (Lit (Bool true)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 15)
                (filename ""))))
             ((value (Lit (Bool false)))
              (loc
               ((line_start 1) (col_start 16) (line_end 1) (col_end 21)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 21)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 21) (filename "")))))) |}];
  parse_and_show "val _ = true || false";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var ||))
                 (loc
                  ((line_start 1) (col_start 13) (line_end 1) (col_end 15)
                   (filename ""))))
                ((value (Lit (Bool true)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 15)
                (filename ""))))
             ((value (Lit (Bool false)))
              (loc
               ((line_start 1) (col_start 16) (line_end 1) (col_end 21)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 21)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 21) (filename "")))))) |}]
;;

(*Test operator precedence *)
let%expect_test "precedence: multiplication before addition" =
  parse_and_show "val _ = 1 + 2 * 3";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var +))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                   (filename ""))))
                ((value (Lit (Int 1)))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                (filename ""))))
             ((value
               (App
                ((value
                  (App
                   ((value (Var *))
                    (loc
                     ((line_start 1) (col_start 14) (line_end 1) (col_end 15)
                      (filename ""))))
                   ((value (Lit (Int 2)))
                    (loc
                     ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 12) (line_end 1) (col_end 15)
                   (filename ""))))
                ((value (Lit (Int 3)))
                 (loc
                  ((line_start 1) (col_start 16) (line_end 1) (col_end 17)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 12) (line_end 1) (col_end 17)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 17)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 17) (filename "")))))) |}]
;;

let%expect_test "precedence: parentheses override" =
  parse_and_show "val _ = (1 + 2) * 3";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var *))
                 (loc
                  ((line_start 1) (col_start 16) (line_end 1) (col_end 17)
                   (filename ""))))
                ((value
                  (App
                   ((value
                     (App
                      ((value (Var +))
                       (loc
                        ((line_start 1) (col_start 11) (line_end 1) (col_end 12)
                         (filename ""))))
                      ((value (Lit (Int 1)))
                       (loc
                        ((line_start 1) (col_start 9) (line_end 1) (col_end 10)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 9) (line_end 1) (col_end 12)
                      (filename ""))))
                   ((value (Lit (Int 2)))
                    (loc
                     ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 15)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 17)
                (filename ""))))
             ((value (Lit (Int 3)))
              (loc
               ((line_start 1) (col_start 18) (line_end 1) (col_end 19)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 19)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 19) (filename "")))))) |}]
;;

let%expect_test "precedence: comparison before logical" =
  parse_and_show "val _ = x > 0 && y < 10";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var &&))
                 (loc
                  ((line_start 1) (col_start 14) (line_end 1) (col_end 16)
                   (filename ""))))
                ((value
                  (App
                   ((value
                     (App
                      ((value (Var >))
                       (loc
                        ((line_start 1) (col_start 10) (line_end 1) (col_end 11)
                         (filename ""))))
                      ((value (Var x))
                       (loc
                        ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 8) (line_end 1) (col_end 11)
                      (filename ""))))
                   ((value (Lit (Int 0)))
                    (loc
                     ((line_start 1) (col_start 12) (line_end 1) (col_end 13)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 13)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 16)
                (filename ""))))
             ((value
               (App
                ((value
                  (App
                   ((value (Var <))
                    (loc
                     ((line_start 1) (col_start 19) (line_end 1) (col_end 20)
                      (filename ""))))
                   ((value (Var y))
                    (loc
                     ((line_start 1) (col_start 17) (line_end 1) (col_end 18)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 17) (line_end 1) (col_end 20)
                   (filename ""))))
                ((value (Lit (Int 10)))
                 (loc
                  ((line_start 1) (col_start 21) (line_end 1) (col_end 23)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 17) (line_end 1) (col_end 23)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 23)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 23) (filename "")))))) |}]
;;

(*Test associativity *)
let%expect_test "left associativity: subtraction" =
  parse_and_show "val _ = 10 - 5 - 2";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var -))
                 (loc
                  ((line_start 1) (col_start 15) (line_end 1) (col_end 16)
                   (filename ""))))
                ((value
                  (App
                   ((value
                     (App
                      ((value (Var -))
                       (loc
                        ((line_start 1) (col_start 11) (line_end 1) (col_end 12)
                         (filename ""))))
                      ((value (Lit (Int 10)))
                       (loc
                        ((line_start 1) (col_start 8) (line_end 1) (col_end 10)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                      (filename ""))))
                   ((value (Lit (Int 5)))
                    (loc
                     ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 14)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 16)
                (filename ""))))
             ((value (Lit (Int 2)))
              (loc
               ((line_start 1) (col_start 17) (line_end 1) (col_end 18)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 18)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 18) (filename "")))))) |}]
;;

let%expect_test "right associativity: logical and" =
  parse_and_show "val _ = a && b && c";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value Any)
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (App
             ((value
               (App
                ((value (Var &&))
                 (loc
                  ((line_start 1) (col_start 10) (line_end 1) (col_end 12)
                   (filename ""))))
                ((value (Var a))
                 (loc
                  ((line_start 1) (col_start 8) (line_end 1) (col_end 9)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 8) (line_end 1) (col_end 12)
                (filename ""))))
             ((value
               (App
                ((value
                  (App
                   ((value (Var &&))
                    (loc
                     ((line_start 1) (col_start 15) (line_end 1) (col_end 17)
                      (filename ""))))
                   ((value (Var b))
                    (loc
                     ((line_start 1) (col_start 13) (line_end 1) (col_end 14)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 13) (line_end 1) (col_end 17)
                   (filename ""))))
                ((value (Var c))
                 (loc
                  ((line_start 1) (col_start 18) (line_end 1) (col_end 19)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 13) (line_end 1) (col_end 19)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 19)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 19) (filename "")))))) |}]
;;

(*Test type declarations *)
let%expect_test "simple enum type" =
  parse_and_show "type color = Red | Green | Blue";
  [%expect
    {|
    ((Type
      ((value
        ((type_name color) (type_params ())
         (type_kind
          (Variant
           (((con_name Red) (con_arg ())) ((con_name Green) (con_arg ()))
            ((con_name Blue) (con_arg ())))))))
       (loc
        ((line_start 1) (col_start 5) (line_end 1) (col_end 31) (filename "")))))) |}]
;;

let%expect_test "parameterized type" =
  parse_and_show "type 'a option = None | Some of 'a";
  [%expect
    {|
    ((Type
      ((value
        ((type_name option) (type_params ('a))
         (type_kind
          (Variant
           (((con_name None) (con_arg ()))
            ((con_name Some) (con_arg ((Var 'a)))))))))
       (loc
        ((line_start 1) (col_start 5) (line_end 1) (col_end 34) (filename "")))))) |}]
;;

let%expect_test "recursive type" =
  parse_and_show "type 'a list = Nil | Cons of 'a * 'a list";
  [%expect
    {|
    ((Type
      ((value
        ((type_name list) (type_params ('a))
         (type_kind
          (Variant
           (((con_name Nil) (con_arg ()))
            ((con_name Cons)
             (con_arg ((Tuple ((Var 'a) (Con list ((Var 'a)))))))))))))
       (loc
        ((line_start 1) (col_start 5) (line_end 1) (col_end 41) (filename "")))))) |}]
;;

let%expect_test "multi-parameter type" =
  parse_and_show "type ('a, 'b) result = Ok of 'a | Error of 'b";
  [%expect
    {|
    ((Type
      ((value
        ((type_name result) (type_params ('a 'b))
         (type_kind
          (Variant
           (((con_name Ok) (con_arg ((Var 'a))))
            ((con_name Error) (con_arg ((Var 'b)))))))))
       (loc
        ((line_start 1) (col_start 5) (line_end 1) (col_end 45) (filename "")))))) |}]
;;

(*Test top-level declarations *)
let%expect_test "top-level val" =
  parse_and_show "val x = 42";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value (Var x))
           (loc
            ((line_start 1) (col_start 4) (line_end 1) (col_end 5) (filename "")))))
         (val_params ())
         (val_body
          ((value (Lit (Int 42)))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 10)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 10) (filename "")))))) |}]
;;

let%expect_test "top-level recursive val" =
  parse_and_show
    "val rec factorial = fun n -> if n = 0 then 1 else n * factorial (n - 1) end";
  [%expect
    {|
    ((Val
      ((value
        ((val_rec true)
         (val_pat
          ((value (Var factorial))
           (loc
            ((line_start 1) (col_start 8) (line_end 1) (col_end 17)
             (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var n))
              (loc
               ((line_start 1) (col_start 24) (line_end 1) (col_end 25)
                (filename ""))))
             ((value
               (If
                ((value
                  (App
                   ((value
                     (App
                      ((value (Var =))
                       (loc
                        ((line_start 1) (col_start 34) (line_end 1) (col_end 35)
                         (filename ""))))
                      ((value (Var n))
                       (loc
                        ((line_start 1) (col_start 32) (line_end 1) (col_end 33)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 32) (line_end 1) (col_end 35)
                      (filename ""))))
                   ((value (Lit (Int 0)))
                    (loc
                     ((line_start 1) (col_start 36) (line_end 1) (col_end 37)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 32) (line_end 1) (col_end 37)
                   (filename ""))))
                ((value (Lit (Int 1)))
                 (loc
                  ((line_start 1) (col_start 43) (line_end 1) (col_end 44)
                   (filename ""))))
                ((value
                  (App
                   ((value
                     (App
                      ((value (Var *))
                       (loc
                        ((line_start 1) (col_start 52) (line_end 1) (col_end 53)
                         (filename ""))))
                      ((value (Var n))
                       (loc
                        ((line_start 1) (col_start 50) (line_end 1) (col_end 51)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 50) (line_end 1) (col_end 53)
                      (filename ""))))
                   ((value
                     (App
                      ((value (Var factorial))
                       (loc
                        ((line_start 1) (col_start 54) (line_end 1) (col_end 63)
                         (filename ""))))
                      ((value
                        (App
                         ((value
                           (App
                            ((value (Var -))
                             (loc
                              ((line_start 1) (col_start 67) (line_end 1)
                               (col_end 68) (filename ""))))
                            ((value (Var n))
                             (loc
                              ((line_start 1) (col_start 65) (line_end 1)
                               (col_end 66) (filename ""))))))
                          (loc
                           ((line_start 1) (col_start 65) (line_end 1)
                            (col_end 68) (filename ""))))
                         ((value (Lit (Int 1)))
                          (loc
                           ((line_start 1) (col_start 69) (line_end 1)
                            (col_end 70) (filename ""))))))
                       (loc
                        ((line_start 1) (col_start 64) (line_end 1) (col_end 71)
                         (filename ""))))))
                    (loc
                     ((line_start 1) (col_start 54) (line_end 1) (col_end 71)
                      (filename ""))))))
                 (loc
                  ((line_start 1) (col_start 50) (line_end 1) (col_end 71)
                   (filename ""))))))
              (loc
               ((line_start 1) (col_start 29) (line_end 1) (col_end 75)
                (filename ""))))))
           (loc
            ((line_start 1) (col_start 24) (line_end 1) (col_end 75)
             (filename "")))))))
       (loc
        ((line_start 1) (col_start 0) (line_end 1) (col_end 75) (filename "")))))) |}]
;;

(*Test complete programs *)
let%expect_test "program: option type and function" =
  parse_and_show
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
    ((Type
      ((value
        ((type_name option) (type_params ('a))
         (type_kind
          (Variant
           (((con_name None) (con_arg ()))
            ((con_name Some) (con_arg ((Var 'a)))))))))
       (loc
        ((line_start 2) (col_start 5) (line_end 2) (col_end 34) (filename "")))))
     (Val
      ((value
        ((val_rec false)
         (val_pat
          ((value (Var map_option))
           (loc
            ((line_start 4) (col_start 4) (line_end 4) (col_end 14)
             (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var f))
              (loc
               ((line_start 4) (col_start 21) (line_end 4) (col_end 22)
                (filename ""))))
             ((value
               (Fun
                ((value (Var opt))
                 (loc
                  ((line_start 4) (col_start 30) (line_end 4) (col_end 33)
                   (filename ""))))
                ((value
                  (Match
                   ((value (Var opt))
                    (loc
                     ((line_start 5) (col_start 8) (line_end 5) (col_end 11)
                      (filename ""))))
                   ((((value (Con None ()))
                      (loc
                       ((line_start 6) (col_start 4) (line_end 6) (col_end 8)
                        (filename ""))))
                     ((value (Con None ()))
                      (loc
                       ((line_start 6) (col_start 12) (line_end 6) (col_end 16)
                        (filename "")))))
                    (((value
                       (Con Some
                        (((value (Var x))
                          (loc
                           ((line_start 7) (col_start 9) (line_end 7)
                            (col_end 10) (filename "")))))))
                      (loc
                       ((line_start 7) (col_start 4) (line_end 7) (col_end 10)
                        (filename ""))))
                     ((value
                       (App
                        ((value (Con Some ()))
                         (loc
                          ((line_start 7) (col_start 14) (line_end 7)
                           (col_end 18) (filename ""))))
                        ((value
                          (App
                           ((value (Var f))
                            (loc
                             ((line_start 7) (col_start 20) (line_end 7)
                              (col_end 21) (filename ""))))
                           ((value (Var x))
                            (loc
                             ((line_start 7) (col_start 22) (line_end 7)
                              (col_end 23) (filename ""))))))
                         (loc
                          ((line_start 7) (col_start 19) (line_end 7)
                           (col_end 24) (filename ""))))))
                      (loc
                       ((line_start 7) (col_start 14) (line_end 7) (col_end 24)
                        (filename ""))))))))
                 (loc
                  ((line_start 5) (col_start 2) (line_end 8) (col_end 5)
                   (filename ""))))))
              (loc
               ((line_start 4) (col_start 30) (line_end 8) (col_end 5)
                (filename ""))))))
           (loc
            ((line_start 4) (col_start 21) (line_end 8) (col_end 5)
             (filename "")))))))
       (loc
        ((line_start 4) (col_start 0) (line_end 8) (col_end 5) (filename "")))))) |}]
;;

let%expect_test "program: list type and functions" =
  parse_and_show
    {|
type 'a list = Nil | Cons of 'a * 'a list

val rec map = fun f -> fun lst ->
  match lst with
  | Nil -> Nil
  | Cons (x, xs) -> Cons (f x, map f xs)
  end

val rec length = fun lst ->
  match lst with
  | Nil -> 0
  | Cons (_, xs) -> 1 + length xs
  end
|};
  [%expect
    {|
    ((Type
      ((value
        ((type_name list) (type_params ('a))
         (type_kind
          (Variant
           (((con_name Nil) (con_arg ()))
            ((con_name Cons)
             (con_arg ((Tuple ((Var 'a) (Con list ((Var 'a)))))))))))))
       (loc
        ((line_start 2) (col_start 5) (line_end 2) (col_end 41) (filename "")))))
     (Val
      ((value
        ((val_rec true)
         (val_pat
          ((value (Var map))
           (loc
            ((line_start 4) (col_start 8) (line_end 4) (col_end 11)
             (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var f))
              (loc
               ((line_start 4) (col_start 18) (line_end 4) (col_end 19)
                (filename ""))))
             ((value
               (Fun
                ((value (Var lst))
                 (loc
                  ((line_start 4) (col_start 27) (line_end 4) (col_end 30)
                   (filename ""))))
                ((value
                  (Match
                   ((value (Var lst))
                    (loc
                     ((line_start 5) (col_start 8) (line_end 5) (col_end 11)
                      (filename ""))))
                   ((((value (Con Nil ()))
                      (loc
                       ((line_start 6) (col_start 4) (line_end 6) (col_end 7)
                        (filename ""))))
                     ((value (Con Nil ()))
                      (loc
                       ((line_start 6) (col_start 11) (line_end 6) (col_end 14)
                        (filename "")))))
                    (((value
                       (Con Cons
                        (((value
                           (Tuple
                            (((value (Var x))
                              (loc
                               ((line_start 7) (col_start 10) (line_end 7)
                                (col_end 11) (filename ""))))
                             ((value (Var xs))
                              (loc
                               ((line_start 7) (col_start 13) (line_end 7)
                                (col_end 15) (filename "")))))))
                          (loc
                           ((line_start 7) (col_start 9) (line_end 7)
                            (col_end 16) (filename "")))))))
                      (loc
                       ((line_start 7) (col_start 4) (line_end 7) (col_end 16)
                        (filename ""))))
                     ((value
                       (App
                        ((value (Con Cons ()))
                         (loc
                          ((line_start 7) (col_start 20) (line_end 7)
                           (col_end 24) (filename ""))))
                        ((value
                          (Tuple
                           (((value
                              (App
                               ((value (Var f))
                                (loc
                                 ((line_start 7) (col_start 26) (line_end 7)
                                  (col_end 27) (filename ""))))
                               ((value (Var x))
                                (loc
                                 ((line_start 7) (col_start 28) (line_end 7)
                                  (col_end 29) (filename ""))))))
                             (loc
                              ((line_start 7) (col_start 26) (line_end 7)
                               (col_end 29) (filename ""))))
                            ((value
                              (App
                               ((value
                                 (App
                                  ((value (Var map))
                                   (loc
                                    ((line_start 7) (col_start 31) (line_end 7)
                                     (col_end 34) (filename ""))))
                                  ((value (Var f))
                                   (loc
                                    ((line_start 7) (col_start 35) (line_end 7)
                                     (col_end 36) (filename ""))))))
                                (loc
                                 ((line_start 7) (col_start 31) (line_end 7)
                                  (col_end 36) (filename ""))))
                               ((value (Var xs))
                                (loc
                                 ((line_start 7) (col_start 37) (line_end 7)
                                  (col_end 39) (filename ""))))))
                             (loc
                              ((line_start 7) (col_start 31) (line_end 7)
                               (col_end 39) (filename "")))))))
                         (loc
                          ((line_start 7) (col_start 25) (line_end 7)
                           (col_end 40) (filename ""))))))
                      (loc
                       ((line_start 7) (col_start 20) (line_end 7) (col_end 40)
                        (filename ""))))))))
                 (loc
                  ((line_start 5) (col_start 2) (line_end 8) (col_end 5)
                   (filename ""))))))
              (loc
               ((line_start 4) (col_start 27) (line_end 8) (col_end 5)
                (filename ""))))))
           (loc
            ((line_start 4) (col_start 18) (line_end 8) (col_end 5)
             (filename "")))))))
       (loc
        ((line_start 4) (col_start 0) (line_end 8) (col_end 5) (filename "")))))
     (Val
      ((value
        ((val_rec true)
         (val_pat
          ((value (Var length))
           (loc
            ((line_start 10) (col_start 8) (line_end 10) (col_end 14)
             (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var lst))
              (loc
               ((line_start 10) (col_start 21) (line_end 10) (col_end 24)
                (filename ""))))
             ((value
               (Match
                ((value (Var lst))
                 (loc
                  ((line_start 11) (col_start 8) (line_end 11) (col_end 11)
                   (filename ""))))
                ((((value (Con Nil ()))
                   (loc
                    ((line_start 12) (col_start 4) (line_end 12) (col_end 7)
                     (filename ""))))
                  ((value (Lit (Int 0)))
                   (loc
                    ((line_start 12) (col_start 11) (line_end 12) (col_end 12)
                     (filename "")))))
                 (((value
                    (Con Cons
                     (((value
                        (Tuple
                         (((value Any)
                           (loc
                            ((line_start 13) (col_start 10) (line_end 13)
                             (col_end 11) (filename ""))))
                          ((value (Var xs))
                           (loc
                            ((line_start 13) (col_start 13) (line_end 13)
                             (col_end 15) (filename "")))))))
                       (loc
                        ((line_start 13) (col_start 9) (line_end 13) (col_end 16)
                         (filename "")))))))
                   (loc
                    ((line_start 13) (col_start 4) (line_end 13) (col_end 16)
                     (filename ""))))
                  ((value
                    (App
                     ((value
                       (App
                        ((value (Var +))
                         (loc
                          ((line_start 13) (col_start 22) (line_end 13)
                           (col_end 23) (filename ""))))
                        ((value (Lit (Int 1)))
                         (loc
                          ((line_start 13) (col_start 20) (line_end 13)
                           (col_end 21) (filename ""))))))
                      (loc
                       ((line_start 13) (col_start 20) (line_end 13) (col_end 23)
                        (filename ""))))
                     ((value
                       (App
                        ((value (Var length))
                         (loc
                          ((line_start 13) (col_start 24) (line_end 13)
                           (col_end 30) (filename ""))))
                        ((value (Var xs))
                         (loc
                          ((line_start 13) (col_start 31) (line_end 13)
                           (col_end 33) (filename ""))))))
                      (loc
                       ((line_start 13) (col_start 24) (line_end 13) (col_end 33)
                        (filename ""))))))
                   (loc
                    ((line_start 13) (col_start 20) (line_end 13) (col_end 33)
                     (filename ""))))))))
              (loc
               ((line_start 11) (col_start 2) (line_end 14) (col_end 5)
                (filename ""))))))
           (loc
            ((line_start 10) (col_start 21) (line_end 14) (col_end 5)
             (filename "")))))))
       (loc
        ((line_start 10) (col_start 0) (line_end 14) (col_end 5) (filename "")))))) |}]
;;

let%expect_test "program: polymorphic functions" =
  parse_and_show
    {|
val id = fun x -> x
val const = fun x -> fun y -> x
val compose = fun f -> fun g -> fun x -> f (g x)
|};
  [%expect
    {|
    ((Val
      ((value
        ((val_rec false)
         (val_pat
          ((value (Var id))
           (loc
            ((line_start 2) (col_start 4) (line_end 2) (col_end 6) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var x))
              (loc
               ((line_start 2) (col_start 13) (line_end 2) (col_end 14)
                (filename ""))))
             ((value (Var x))
              (loc
               ((line_start 2) (col_start 18) (line_end 2) (col_end 19)
                (filename ""))))))
           (loc
            ((line_start 2) (col_start 13) (line_end 2) (col_end 19)
             (filename "")))))))
       (loc
        ((line_start 2) (col_start 0) (line_end 2) (col_end 19) (filename "")))))
     (Val
      ((value
        ((val_rec false)
         (val_pat
          ((value (Var const))
           (loc
            ((line_start 3) (col_start 4) (line_end 3) (col_end 9) (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var x))
              (loc
               ((line_start 3) (col_start 16) (line_end 3) (col_end 17)
                (filename ""))))
             ((value
               (Fun
                ((value (Var y))
                 (loc
                  ((line_start 3) (col_start 25) (line_end 3) (col_end 26)
                   (filename ""))))
                ((value (Var x))
                 (loc
                  ((line_start 3) (col_start 30) (line_end 3) (col_end 31)
                   (filename ""))))))
              (loc
               ((line_start 3) (col_start 25) (line_end 3) (col_end 31)
                (filename ""))))))
           (loc
            ((line_start 3) (col_start 16) (line_end 3) (col_end 31)
             (filename "")))))))
       (loc
        ((line_start 3) (col_start 0) (line_end 3) (col_end 31) (filename "")))))
     (Val
      ((value
        ((val_rec false)
         (val_pat
          ((value (Var compose))
           (loc
            ((line_start 4) (col_start 4) (line_end 4) (col_end 11)
             (filename "")))))
         (val_params ())
         (val_body
          ((value
            (Fun
             ((value (Var f))
              (loc
               ((line_start 4) (col_start 18) (line_end 4) (col_end 19)
                (filename ""))))
             ((value
               (Fun
                ((value (Var g))
                 (loc
                  ((line_start 4) (col_start 27) (line_end 4) (col_end 28)
                   (filename ""))))
                ((value
                  (Fun
                   ((value (Var x))
                    (loc
                     ((line_start 4) (col_start 36) (line_end 4) (col_end 37)
                      (filename ""))))
                   ((value
                     (App
                      ((value (Var f))
                       (loc
                        ((line_start 4) (col_start 41) (line_end 4) (col_end 42)
                         (filename ""))))
                      ((value
                        (App
                         ((value (Var g))
                          (loc
                           ((line_start 4) (col_start 44) (line_end 4)
                            (col_end 45) (filename ""))))
                         ((value (Var x))
                          (loc
                           ((line_start 4) (col_start 46) (line_end 4)
                            (col_end 47) (filename ""))))))
                       (loc
                        ((line_start 4) (col_start 43) (line_end 4) (col_end 48)
                         (filename ""))))))
                    (loc
                     ((line_start 4) (col_start 41) (line_end 4) (col_end 48)
                      (filename ""))))))
                 (loc
                  ((line_start 4) (col_start 36) (line_end 4) (col_end 48)
                   (filename ""))))))
              (loc
               ((line_start 4) (col_start 27) (line_end 4) (col_end 48)
                (filename ""))))))
           (loc
            ((line_start 4) (col_start 18) (line_end 4) (col_end 48)
             (filename "")))))))
       (loc
        ((line_start 4) (col_start 0) (line_end 4) (col_end 48) (filename "")))))) |}]
;;

(*Test error cases *)
let%expect_test "missing closing paren" =
  parse_and_show "(1 + 2";
  [%expect {| Parse error at line 1, column 0 |}]
;;

let%expect_test "incomplete if expression" =
  parse_and_show "if true then 1";
  [%expect {| Parse error at line 1, column 0 |}]
;;

let%expect_test "incomplete match" =
  parse_and_show "match x with";
  [%expect {| Parse error at line 1, column 0 |}]
;;
