(** Unit tests for the variance lattice. *)

open Rox

let show v = Printf.printf "%s\n" (Variance.to_string v)

let%expect_test "join: bivariant is identity" =
  show (Variance.join Bivariant Covariant);
  show (Variance.join Contravariant Bivariant);
  show (Variance.join Bivariant Bivariant);
  [%expect {|
    covariant
    contravariant
    bivariant |}]
;;

let%expect_test "join: matching variances are idempotent" =
  show (Variance.join Covariant Covariant);
  show (Variance.join Contravariant Contravariant);
  show (Variance.join Invariant Invariant);
  [%expect {|
    covariant
    contravariant
    invariant |}]
;;

let%expect_test "join: opposing variances are invariant" =
  show (Variance.join Covariant Contravariant);
  show (Variance.join Contravariant Covariant);
  show (Variance.join Strictly_covariant Contravariant);
  show (Variance.join Contravariant Strictly_covariant);
  [%expect {|
    invariant
    invariant
    invariant
    invariant |}]
;;

let%expect_test "join: the two levels of covariance" =
  show (Variance.join Strictly_covariant Strictly_covariant);
  show (Variance.join Strictly_covariant Covariant);
  show (Variance.join Covariant Strictly_covariant);
  show (Variance.join Bivariant Strictly_covariant);
  show (Variance.join Strictly_covariant Invariant);
  [%expect
    {|
    strictly covariant
    covariant
    covariant
    strictly covariant
    invariant |}]
;;

let%expect_test "join: invariant absorbs everything" =
  show (Variance.join Invariant Covariant);
  show (Variance.join Covariant Invariant);
  show (Variance.join Invariant Contravariant);
  show (Variance.join Contravariant Invariant);
  [%expect {|
    invariant
    invariant
    invariant
    invariant |}]
;;

let%expect_test "compose: bivariant is the absorbing zero" =
  show (Variance.compose Bivariant Covariant);
  show (Variance.compose Bivariant Contravariant);
  show (Variance.compose Bivariant Invariant);
  show (Variance.compose Covariant Bivariant);
  show (Variance.compose Contravariant Bivariant);
  show (Variance.compose Invariant Bivariant);
  [%expect
    {|
    bivariant
    bivariant
    bivariant
    bivariant
    bivariant
    bivariant |}]
;;

let%expect_test "compose: invariant is the absorbing top (modulo bivariant)" =
  show (Variance.compose Invariant Covariant);
  show (Variance.compose Invariant Contravariant);
  show (Variance.compose Covariant Invariant);
  show (Variance.compose Contravariant Invariant);
  [%expect {|
    invariant
    invariant
    invariant
    invariant |}]
;;

let%expect_test "compose: covariant outer passes inner through" =
  show (Variance.compose Covariant Covariant);
  show (Variance.compose Covariant Contravariant);
  [%expect {|
    covariant
    contravariant |}]
;;

let%expect_test "compose: contravariant outer flips inner" =
  show (Variance.compose Contravariant Covariant);
  show (Variance.compose Contravariant Contravariant);
  [%expect {|
    contravariant
    covariant |}]
;;

(* Strictness survives composition only when both sides are strict: a
   double negation composes to plain covariance, not back to strict
   covariance. *)
let%expect_test "compose: strict covariance" =
  show (Variance.compose Strictly_covariant Strictly_covariant);
  show (Variance.compose Strictly_covariant Covariant);
  show (Variance.compose Covariant Strictly_covariant);
  show (Variance.compose Strictly_covariant Contravariant);
  show (Variance.compose Contravariant Strictly_covariant);
  show (Variance.compose Bivariant Strictly_covariant);
  show (Variance.compose Invariant Strictly_covariant);
  [%expect
    {|
    strictly covariant
    covariant
    covariant
    contravariant
    contravariant
    bivariant
    invariant |}]
;;

(** Print an [allows_declared] check as "inferred ≤ declared", as
    subtyping is normally written. *)
let show_allows ~declared ~inferred =
  Printf.printf
    "%s ≤ %s: %b\n"
    (Variance.to_string inferred)
    (Variance.to_string declared)
    (Variance.allows_declared ~declared ~inferred)
;;

let%expect_test "allows_declared: bivariant inferred is always allowed" =
  show_allows ~declared:Covariant ~inferred:Bivariant;
  show_allows ~declared:Contravariant ~inferred:Bivariant;
  show_allows ~declared:Invariant ~inferred:Bivariant;
  show_allows ~declared:Bivariant ~inferred:Bivariant;
  [%expect
    {|
    bivariant ≤ covariant: true
    bivariant ≤ contravariant: true
    bivariant ≤ invariant: true
    bivariant ≤ bivariant: true |}]
;;

let%expect_test "allows_declared: matching is allowed" =
  show_allows ~declared:Covariant ~inferred:Covariant;
  show_allows ~declared:Contravariant ~inferred:Contravariant;
  show_allows ~declared:Strictly_covariant ~inferred:Strictly_covariant;
  [%expect
    {|
    covariant ≤ covariant: true
    contravariant ≤ contravariant: true
    strictly covariant ≤ strictly covariant: true |}]
;;

let%expect_test "allows_declared: plain covariance allows strict usage, not vice versa" =
  show_allows ~declared:Covariant ~inferred:Strictly_covariant;
  show_allows ~declared:Strictly_covariant ~inferred:Covariant;
  show_allows ~declared:Strictly_covariant ~inferred:Bivariant;
  show_allows ~declared:Strictly_covariant ~inferred:Contravariant;
  show_allows ~declared:Strictly_covariant ~inferred:Invariant;
  show_allows ~declared:Contravariant ~inferred:Strictly_covariant;
  show_allows ~declared:Bivariant ~inferred:Strictly_covariant;
  show_allows ~declared:Invariant ~inferred:Strictly_covariant;
  [%expect
    {|
    strictly covariant ≤ covariant: true
    covariant ≤ strictly covariant: false
    bivariant ≤ strictly covariant: true
    contravariant ≤ strictly covariant: false
    invariant ≤ strictly covariant: false
    strictly covariant ≤ contravariant: false
    strictly covariant ≤ bivariant: false
    strictly covariant ≤ invariant: true |}]
;;

let%expect_test "allows_declared: invariant accepts anything" =
  show_allows ~declared:Invariant ~inferred:Covariant;
  show_allows ~declared:Invariant ~inferred:Contravariant;
  show_allows ~declared:Invariant ~inferred:Invariant;
  [%expect
    {|
    covariant ≤ invariant: true
    contravariant ≤ invariant: true
    invariant ≤ invariant: true |}]
;;

let%expect_test "allows_declared: opposing variance is rejected" =
  show_allows ~declared:Covariant ~inferred:Contravariant;
  show_allows ~declared:Contravariant ~inferred:Covariant;
  show_allows ~declared:Bivariant ~inferred:Covariant;
  show_allows ~declared:Bivariant ~inferred:Invariant;
  show_allows ~declared:Covariant ~inferred:Invariant;
  show_allows ~declared:Contravariant ~inferred:Invariant;
  [%expect
    {|
    contravariant ≤ covariant: false
    covariant ≤ contravariant: false
    covariant ≤ bivariant: false
    invariant ≤ bivariant: false
    invariant ≤ covariant: false
    invariant ≤ contravariant: false |}]
;;

let%expect_test "to_short_string" =
  Printf.printf "[%s]\n" (Variance.to_short_string Bivariant);
  Printf.printf "[%s]\n" (Variance.to_short_string Strictly_covariant);
  Printf.printf "[%s]\n" (Variance.to_short_string Covariant);
  Printf.printf "[%s]\n" (Variance.to_short_string Contravariant);
  Printf.printf "[%s]\n" (Variance.to_short_string Invariant);
  [%expect {|
    [+-]
    [++]
    [+]
    [-]
    [] |}]
;;

let%expect_test "of_ast_option" =
  let show_opt = function
    | None -> "None"
    | Some v -> "Some " ^ Variance.to_string v
  in
  Printf.printf "%s\n" (show_opt (Variance.of_ast_option None));
  Printf.printf "%s\n" (show_opt (Variance.of_ast_option (Some Ast.Strictly_covariant)));
  Printf.printf "%s\n" (show_opt (Variance.of_ast_option (Some Ast.Covariant)));
  Printf.printf "%s\n" (show_opt (Variance.of_ast_option (Some Ast.Contravariant)));
  Printf.printf "%s\n" (show_opt (Variance.of_ast_option (Some Ast.Bivariant)));
  [%expect
    {|
    None
    Some strictly covariant
    Some covariant
    Some contravariant
    Some bivariant |}]
;;
