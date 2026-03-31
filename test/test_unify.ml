(** Comprehensive unification tests using expect tests *)

open Rox

(** Helper to create a fresh type variable for testing *)
let fresh_tvar () = Types.fresh_var ()

(** Helper to run unification and show result *)
let test_unify t1 t2 =
  try
    Unify.unify t1 t2;
    Printf.printf "Unified successfully\n";
    Printf.printf "t1 = %s\n" (Types.string_of_ty t1);
    Printf.printf "t2 = %s\n" (Types.string_of_ty t2)
  with
  | Unify.Unification_error (ty1, ty2, msg) ->
    Printf.printf "Unification error: %s\n" msg;
    Printf.printf "Cannot unify %s with %s\n" (Types.string_of_ty ty1) (Types.string_of_ty ty2)
;;

(** Test basic type unification *)
let%expect_test "unify identical concrete types" =
  let t_int = Types.Con "int" in
  let t_int' = Types.Con "int" in
  test_unify t_int t_int';
  [%expect
    {|
    Unified successfully
    t1 = int
    t2 = int |}]
;;
(* CR: It looks like you are using ordinary strings to represent
   type identifiers in the semantic representation of types. This
   is not a good design choice. Instead you should make an identifier
   type that is a pair of the name of the identifier and a unique
   "stamp" integer. Anything that you can look up from the type
   environment should be using some form of identifier type. Then the
   environment should support looking up information based on the name
   or based on the specific identifier. (In the OCaml compiler the
   functions to lookup by name are called e.g. [lookup_type] whilst the
   ones to lookup by name are called e.g. [find_type].

   To help avoid bugs it is probably best to have different identifier
   types for the different namespaces (e.g. types, values, constructors
   etc.). *)

let%expect_test "unify conflicting concrete types" =
  let t_int = Types.Con "int" in
  let t_bool = Types.Con "bool" in
  test_unify t_int t_bool;
  [%expect
    {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

(** Test type variable unification *)
let%expect_test "unify type variable with concrete type" =
  let tv = fresh_tvar () in
  let t_int = Types.Con "int" in
  test_unify tv t_int;
  [%expect
    {|
    Unified successfully
    t1 = int
    t2 = int |}]
;;

let%expect_test "unify two type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  test_unify tv1 tv2;
  (* After unification, both should refer to the same type *)
  [%expect
    {|
    Unified successfully
    t1 = 'a
    t2 = 'a |}]
;;

let%expect_test "unify type variable with itself" =
  let tv = fresh_tvar () in
  test_unify tv tv;
  [%expect
    {|
    Unified successfully
    t1 = 'a
    t2 = 'a |}]
;;

(** Test arrow type unification *)
let%expect_test "unify arrow types with concrete types" =
  let t1 = Types.Arrow (Types.Con "int", Types.Con "bool") in
  let t2 = Types.Arrow (Types.Con "int", Types.Con "bool") in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int -> bool
    t2 = int -> bool |}]
;;

let%expect_test "unify arrow types with different argument types" =
  let t1 = Types.Arrow (Types.Con "int", Types.Con "bool") in
  let t2 = Types.Arrow (Types.Con "bool", Types.Con "bool") in
  test_unify t1 t2;
  [%expect
    {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

let%expect_test "unify arrow types with different return types" =
  let t1 = Types.Arrow (Types.Con "int", Types.Con "bool") in
  let t2 = Types.Arrow (Types.Con "int", Types.Con "int") in
  test_unify t1 t2;
  [%expect
    {|
    Unification error: Type mismatch
    Cannot unify bool with int |}]
;;

let%expect_test "unify arrow types with type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let t1 = Types.Arrow (tv1, tv2) in
  let t2 = Types.Arrow (Types.Con "int", Types.Con "bool") in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int -> bool
    t2 = int -> bool |}]
;;

(** Test tuple type unification *)
let%expect_test "unify tuple types" =
  let t1 = Types.Tuple [ Types.Con "int"; Types.Con "bool" ] in
  let t2 = Types.Tuple [ Types.Con "int"; Types.Con "bool" ] in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int * bool
    t2 = int * bool |}]
;;

let%expect_test "unify tuples with different lengths" =
  let t1 = Types.Tuple [ Types.Con "int"; Types.Con "bool" ] in
  let t2 = Types.Tuple [ Types.Con "int" ] in
  test_unify t1 t2;
  [%expect
    {|
    Unification error: Tuple arity mismatch
    Cannot unify int * bool with int |}]
;;

let%expect_test "unify tuples with type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let t1 = Types.Tuple [ tv1; tv2 ] in
  let t2 = Types.Tuple [ Types.Con "int"; Types.Con "bool" ] in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int * bool
    t2 = int * bool |}]
;;

(** Test occurs check *)
let%expect_test "occurs check: direct cycle" =
  let tv = fresh_tvar () in
  let t_arrow = Types.Arrow (tv, Types.Con "int") in
  test_unify tv t_arrow;
  [%expect
    {|
    Unification error: Occurs check failed (infinite type)
    Cannot unify 'a with 'a -> int |}]
;;

let%expect_test "occurs check: indirect cycle" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let t1 = Types.Arrow (tv1, tv2) in
  let t2 = Types.Arrow (Types.Con "int", tv1) in
  test_unify t1 t2;
  [%expect
    {|
    Unification error: Occurs check failed (infinite type)
    Cannot unify 'a with int -> 'a |}]
;;

(** Test complex nested types *)
let%expect_test "unify nested arrow types" =
  (* ('a -> 'b) -> 'c   with   (int -> bool) -> unit *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let tv_c = fresh_tvar () in
  let t1 = Types.Arrow (Types.Arrow (tv_a, tv_b), tv_c) in
  let t2 =
    Types.Arrow (Types.Arrow (Types.Con "int", Types.Con "bool"), Types.Con "unit")
  in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = (int -> bool) -> unit
    t2 = (int -> bool) -> unit |}]
;;

let%expect_test "unify lists (type application)" =
  (* 'a list with int list *)
  let tv_a = fresh_tvar () in
  let t1 = Types.App ([ tv_a ], "list") in
  let t2 = Types.App ([ Types.Con "int" ], "list") in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int list
    t2 = int list |}]
;;

let%expect_test "unify option types with different parameters" =
  let t1 = Types.App ([ Types.Con "int" ], "option") in
  let t2 = Types.App ([ Types.Con "bool" ], "option") in
  test_unify t1 t2;
  [%expect
    {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

let%expect_test "unify nested type applications" =
  (* ('a list) list with (int list) list *)
  let tv_a = fresh_tvar () in
  let t1 = Types.App ([ Types.App ([ tv_a ], "list") ], "list") in
  let t2 = Types.App ([ Types.App ([ Types.Con "int" ], "list") ], "list") in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = (int list) list
    t2 = (int list) list |}]
;;

(** Test chaining of type variable bindings *)
let%expect_test "chain type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let tv3 = fresh_tvar () in
  (* Unify tv1 with tv2 *)
  test_unify tv1 tv2;
  [%expect
    {|
    Unified successfully
    t1 = 'a
    t2 = 'a |}];
  (* Unify tv2 with tv3 *)
  test_unify tv2 tv3;
  [%expect
    {|
    Unified successfully
    t1 = 'a
    t2 = 'a |}];
  (* Now unify tv1 with int - should propagate to all *)
  test_unify tv1 (Types.Con "int");
  [%expect
    {|
    Unified successfully
    t1 = int
    t2 = int |}];
  (* Check that tv2 and tv3 are also int now *)
  Printf.printf "tv2 = %s\n" (Types.string_of_ty tv2);
  Printf.printf "tv3 = %s\n" (Types.string_of_ty tv3);
  [%expect {|
    tv2 = int
    tv3 = int |}]
;;

(** Test unification with multiple constraints *)
let%expect_test "multiple constraints on same variable" =
  let tv = fresh_tvar () in
  (* First constraint: tv = int *)
  test_unify tv (Types.Con "int");
  [%expect
    {|
    Unified successfully
    t1 = int
    t2 = int |}];
  (* Second constraint: tv = int (should succeed) *)
  test_unify tv (Types.Con "int");
  [%expect
    {|
    Unified successfully
    t1 = int
    t2 = int |}];
  (* Third constraint: tv = bool (should fail) *)
  test_unify tv (Types.Con "bool");
  [%expect
    {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

(** Test real-world scenarios *)
let%expect_test "unify identity function type" =
  (* 'a -> 'a with int -> int *)
  let tv = fresh_tvar () in
  let t1 = Types.Arrow (tv, tv) in
  let t2 = Types.Arrow (Types.Con "int", Types.Con "int") in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int -> int
    t2 = int -> int |}]
;;

let%expect_test "unify map function type" =
  (* ('a -> 'b) -> 'a list -> 'b list *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let t_map =
    Types.Arrow
      ( Types.Arrow (tv_a, tv_b)
      , Types.Arrow (Types.App ([ tv_a ], "list"), Types.App ([ tv_b ], "list")) )
  in
  (* (int -> bool) -> int list -> bool list *)
  let t_concrete =
    Types.Arrow
      ( Types.Arrow (Types.Con "int", Types.Con "bool")
      , Types.Arrow
          ( Types.App ([ Types.Con "int" ], "list")
          , Types.App ([ Types.Con "bool" ], "list") ) )
  in
  test_unify t_map t_concrete;
  [%expect
    {|
    Unified successfully
    t1 = (int -> bool) -> int list -> bool list
    t2 = (int -> bool) -> int list -> bool list |}]
;;

let%expect_test "unify pair type" =
  (* ('a, 'b) with (int, bool) *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let t1 = Types.Tuple [ tv_a; tv_b ] in
  let t2 = Types.Tuple [ Types.Con "int"; Types.Con "bool" ] in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    t1 = int * bool
    t2 = int * bool |}]
;;
