(*Comprehensive unification tests using expect tests *)

open Rox

(* Look up a type identifier by name, failing if it is not bound *)
let type_id name env =
  match Env.lookup_type name env with
  | Some info -> info.ident
  | None -> assert false
;;

(* Look up a value identifier by name, failing if it is not bound *)
let value_ident name env =
  match Env.lookup_value name env with
  | Some info -> info.ident
  | None -> assert false
;;

(* Look up a constructor by name, failing if it is not bound *)
let con_info name env =
  match Env.lookup_constructor name env with
  | Some info -> info
  | None -> assert false
;;

(* Look up a constructor identifier by name, failing if it is not bound *)
let con_ident name env = (con_info name env).ident

(* Extend an environment with Rox source declarations. *)
let extend = Infer_program.extend_env_from_string

(* Build a test environment with common types *)
let test_env =
  extend
    Env.initial
    {|
      type 'a list = Nil | Cons of 'a * 'a list
      type 'a option = None | Some of 'a
    |}
;;

let int_id = type_id "int" test_env
let bool_id = type_id "bool" test_env
let unit_id = type_id "unit" test_env
let list_id = type_id "list" test_env
let option_id = type_id "option" test_env

(* Create fresh type variables at the test env's level *)
let fresh_tvar () = Env.fresh_var test_env

(* Run the occurs check of [tvar] in [ty] and print the result.
   [tvar] must be a Types.Var. *)
let test_occurs ?(env = test_env) (tvar : Types.ty) ty =
  let tv =
    match tvar with
    | Types.Var tv -> tv
    | _ -> assert false
  in
  match Unify.For_testing.occurs env tv ty with
  | Absent -> Printf.printf "Absent\n"
  | Absent_after_expansion ty ->
    Printf.printf "Absent_after_expansion(%s)\n" (Print.string_of_ty ty)
  | Present -> Printf.printf "Present\n"
;;

(*Helper to run unification and show result *)
let test_unify ?(env = test_env) (lhs : Types.ty) (rhs : Types.ty) =
  try
    Unify.unify env lhs rhs;
    let lhs_str, rhs_str = Print.string_of_ty_pair lhs rhs in
    Printf.printf "Unified successfully\n";
    Printf.printf "LHS = %s\n" lhs_str;
    Printf.printf "RHS = %s\n" rhs_str
  with
  | Unify.Unification_error (ty1, ty2, msg) ->
    let ty1_str, ty2_str = Print.string_of_ty_pair ty1 ty2 in
    Printf.printf "Unification error: %s\n" msg;
    Printf.printf "Cannot unify %s with %s\n" ty1_str ty2_str
;;

(*Test basic type unification *)
let%expect_test "unify identical concrete types" =
  let t_int = Types.constr int_id [] in
  let t_int2 = Types.constr int_id [] in
  test_unify t_int t_int2;
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int |}]
;;

let%expect_test "unify conflicting concrete types" =
  let t_int = Types.constr int_id [] in
  let t_bool = Types.constr bool_id [] in
  test_unify t_int t_bool;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

(*Test type variable unification *)
let%expect_test "unify type variable with concrete type" =
  let tv = fresh_tvar () in
  let t_int = Types.constr int_id [] in
  test_unify tv t_int;
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int |}]
;;

let%expect_test "unify two type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  test_unify tv1 tv2;
  [%expect {|
    Unified successfully
    LHS = 'a
    RHS = 'a |}]
;;

let%expect_test "unify type variable with itself" =
  let tv = fresh_tvar () in
  test_unify tv tv;
  [%expect {|
    Unified successfully
    LHS = 'a
    RHS = 'a |}]
;;

(*Test arrow type unification *)
let%expect_test "unify arrow types with concrete types" =
  let t1 = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  let t2 = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int -> bool
    RHS = int -> bool |}]
;;

let%expect_test "unify arrow types with different argument types" =
  let t1 = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  let t2 = Types.Arrow (Types.constr bool_id [], Types.constr bool_id []) in
  test_unify t1 t2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

let%expect_test "unify arrow types with different return types" =
  let t1 = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  let t2 = Types.Arrow (Types.constr int_id [], Types.constr int_id []) in
  test_unify t1 t2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify bool with int |}]
;;

let%expect_test "unify arrow types with type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let t1 = Types.Arrow (tv1, tv2) in
  let t2 = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int -> bool
    RHS = int -> bool |}]
;;

(*Test tuple type unification *)
let%expect_test "unify tuple types" =
  let t1 = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  let t2 = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int * bool
    RHS = int * bool |}]
;;

let%expect_test "unify tuples with different lengths" =
  let t1 = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  let t2 = Types.Tuple [ Types.constr int_id [] ] in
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
  let t2 = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int * bool
    RHS = int * bool |}]
;;

(*Test occurs check *)
let%expect_test "occurs check: direct cycle" =
  let tv = fresh_tvar () in
  let t_arrow = Types.Arrow (tv, Types.constr int_id []) in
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
  let t2 = Types.Arrow (Types.constr int_id [], tv1) in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int -> int
    RHS = int -> int |}]
;;

(*Test complex nested types *)
let%expect_test "unify nested arrow types" =
  (* ('a -> 'b) -> 'c   with   (int -> bool) -> unit *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let tv_c = fresh_tvar () in
  let t1 = Types.Arrow (Types.Arrow (tv_a, tv_b), tv_c) in
  let t2 =
    Types.Arrow
      ( Types.Arrow (Types.constr int_id [], Types.constr bool_id [])
      , Types.constr unit_id [] )
  in
  test_unify t1 t2;
  [%expect
    {|
    Unified successfully
    LHS = (int -> bool) -> unit
    RHS = (int -> bool) -> unit |}]
;;

let%expect_test "unify parameterised type constructors" =
  let tv_a = fresh_tvar () in
  let t1 = Types.constr list_id [ tv_a ] in
  let t2 = Types.constr list_id [ Types.constr int_id [] ] in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int list
    RHS = int list |}]
;;

let%expect_test "unify option types with different parameters" =
  let t1 = Types.constr option_id [ Types.constr int_id [] ] in
  let t2 = Types.constr option_id [ Types.constr bool_id [] ] in
  test_unify t1 t2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

let%expect_test "unify nested type applications" =
  (* ('a list) list with (int list) list *)
  let tv_a = fresh_tvar () in
  let t1 = Types.constr list_id [ Types.constr list_id [ tv_a ] ] in
  let t2 = Types.constr list_id [ Types.constr list_id [ Types.constr int_id [] ] ] in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int list list
    RHS = int list list |}]
;;

(*Test chaining of type variable bindings *)
let%expect_test "chain type variables" =
  let tv1 = fresh_tvar () in
  let tv2 = fresh_tvar () in
  let tv3 = fresh_tvar () in
  (* Unify tv1 with tv2 *)
  test_unify tv1 tv2;
  [%expect {|
    Unified successfully
    LHS = 'a
    RHS = 'a |}];
  (* Unify tv2 with tv3 *)
  test_unify tv2 tv3;
  [%expect {|
    Unified successfully
    LHS = 'a
    RHS = 'a |}];
  (* Now unify tv1 with int - should propagate to all *)
  test_unify tv1 (Types.constr int_id []);
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int |}];
  (* Check that tv2 and tv3 are also int now *)
  Printf.printf "tv2 = %s\n" (Print.string_of_ty tv2);
  Printf.printf "tv3 = %s\n" (Print.string_of_ty tv3);
  [%expect {|
    tv2 = int
    tv3 = int |}]
;;

(*Test unification with multiple constraints *)
let%expect_test "multiple constraints on same variable" =
  let tv = fresh_tvar () in
  (* First constraint: tv = int *)
  test_unify tv (Types.constr int_id []);
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int |}];
  (* Second constraint: tv = int (should succeed) *)
  test_unify tv (Types.constr int_id []);
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int |}];
  (* Third constraint: tv = bool (should fail) *)
  test_unify tv (Types.constr bool_id []);
  [%expect {|
    Unification error: Type mismatch
    Cannot unify int with bool |}]
;;

(*Test real-world scenarios *)
let%expect_test "unify identity function type" =
  (* 'a -> 'a with int -> int *)
  let tv = fresh_tvar () in
  let t1 = Types.Arrow (tv, tv) in
  let t2 = Types.Arrow (Types.constr int_id [], Types.constr int_id []) in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int -> int
    RHS = int -> int |}]
;;

let%expect_test "unify map function type" =
  (* ('a -> 'b) -> 'a list -> 'b list *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let t_map =
    Types.Arrow
      ( Types.Arrow (tv_a, tv_b)
      , Types.Arrow (Types.constr list_id [ tv_a ], Types.constr list_id [ tv_b ]) )
  in
  (* (int -> bool) -> int list -> bool list *)
  let t_concrete =
    Types.Arrow
      ( Types.Arrow (Types.constr int_id [], Types.constr bool_id [])
      , Types.Arrow
          ( Types.constr list_id [ Types.constr int_id [] ]
          , Types.constr list_id [ Types.constr bool_id [] ] ) )
  in
  test_unify t_map t_concrete;
  [%expect
    {|
    Unified successfully
    LHS = (int -> bool) -> int list -> bool list
    RHS = (int -> bool) -> int list -> bool list |}]
;;

let%expect_test "unify pair type" =
  (* ('a, 'b) with (int, bool) *)
  let tv_a = fresh_tvar () in
  let tv_b = fresh_tvar () in
  let t1 = Types.Tuple [ tv_a; tv_b ] in
  let t2 = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  test_unify t1 t2;
  [%expect {|
    Unified successfully
    LHS = int * bool
    RHS = int * bool |}]
;;

(* Test scope escape *)
let%expect_test "scope escape: type escapes its definition scope" =
  (* Create a type variable at the outer level *)
  let tv = fresh_tvar () in
  (* Add a type definition -- this bumps the level, giving it a higher scope *)
  let local_env = extend test_env "type local = Local" in
  let local_ty = Types.constr (type_id "local" local_env) [] in
  (* Unifying should fail: the type's scope is higher than the variable's level *)
  test_unify ~env:local_env tv local_ty;
  [%expect
    {|
    Unification error: Type local escapes its scope
    Cannot unify 'a with local |}]
;;

(* Test generalization and instantiation *)

let%expect_test "generalize monomorphic type" =
  let t_int = Types.constr int_id [] in
  let scheme = Unify.generalize test_env t_int in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| int |}]
;;

let%expect_test "generalize polymorphic type" =
  let env = Env.enter_level test_env in
  let tv = Env.fresh_var env in
  let ty = Types.Arrow (tv, tv) in
  let scheme = Unify.generalize test_env ty in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a. 'a -> 'a |}]
;;

let%expect_test "generalize partially constrained type" =
  let env = Env.enter_level test_env in
  let tv1 = Env.fresh_var env in
  let tv2 = Env.fresh_var env in
  (* Constrain tv1 to int *)
  Unify.unify env tv1 (Types.constr int_id []);
  let ty = Types.Arrow (tv1, tv2) in
  let scheme = Unify.generalize test_env ty in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a. int -> 'a |}]
;;

let%expect_test "instantiate creates fresh variables" =
  let env = Env.enter_level test_env in
  let tv = Env.fresh_var env in
  let scheme = Unify.generalize test_env (Types.Arrow (tv, tv)) in
  let inst1 = Unify.instantiate test_env scheme in
  let inst2 = Unify.instantiate test_env scheme in
  (* Each instantiation should produce independent variables *)
  Unify.unify
    test_env
    inst1
    (Types.Arrow (Types.constr int_id [], Types.constr int_id []));
  Printf.printf "inst1 = %s\n" (Print.string_of_ty inst1);
  Printf.printf "inst2 = %s\n" (Print.string_of_ty inst2);
  [%expect {|
    inst1 = int -> int
    inst2 = 'a -> 'a |}]
;;

let%expect_test "instantiate monomorphic scheme returns body" =
  let mono = Types.mono (Types.constr int_id []) in
  let inst = Unify.instantiate test_env mono in
  Printf.printf "inst = %s\n" (Print.string_of_ty inst);
  [%expect {| inst = int |}]
;;

let%expect_test "generalize with multiple free variables" =
  let env = Env.enter_level test_env in
  let tv1 = Env.fresh_var env in
  let tv2 = Env.fresh_var env in
  let tv3 = Env.fresh_var env in
  let ty = Types.Arrow (tv1, Types.Arrow (tv2, tv3)) in
  let scheme = Unify.generalize test_env ty in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a 'b 'c. 'a -> 'b -> 'c |}]
;;

let%expect_test "generalize does not quantify env-bound variables" =
  let tv = Env.fresh_var test_env in
  let env = Env.enter_level test_env in
  let tv2 = Env.fresh_var env in
  let ty = Types.Arrow (tv, tv2) in
  let scheme = Unify.generalize test_env ty in
  (* tv is at test_env's level so should not be generalized;
     tv2 is at the inner level so should be *)
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a. 'b -> 'a |}]
;;

let%expect_test "generalize type in constr args" =
  let env = Env.enter_level test_env in
  let tv = Env.fresh_var env in
  let ty = Types.constr list_id [ tv ] in
  let scheme = Unify.generalize test_env ty in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a. 'a list |}]
;;

let%expect_test "generalize type in tuple" =
  let env = Env.enter_level test_env in
  let tv1 = Env.fresh_var env in
  let tv2 = Env.fresh_var env in
  let ty = Types.Tuple [ tv1; tv2 ] in
  let scheme = Unify.generalize test_env ty in
  Printf.printf "%s\n" (Print.string_of_scheme scheme);
  [%expect {| 'a 'b. 'a * 'b |}]
;;

(* Test instantiate_constructor *)

let%expect_test "instantiate parameterised constructor" =
  let con_env = extend test_env "type 'a box = Box of 'a" in
  let con_info = con_info "Box" con_env in
  let fresh_args, fresh_result = Unify.instantiate_constructor con_env con_info in
  Printf.printf
    "args = %s\n"
    (String.concat ", " (List.map Print.string_of_ty fresh_args));
  Printf.printf "result = %s\n" (Print.string_of_ty fresh_result);
  (* The arg and result should share a fresh variable *)
  (match fresh_args with
   | [ arg ] ->
     Unify.unify con_env arg (Types.constr int_id []);
     Printf.printf "after unify: result = %s\n" (Print.string_of_ty fresh_result)
   | _ -> ());
  [%expect {|
    args = 'a
    result = 'a box
    after unify: result = int box |}]
;;

let%expect_test "instantiate nullary constructor" =
  let color_env = extend test_env "type color = Red" in
  let con_info = con_info "Red" color_env in
  let fresh_args, fresh_result = Unify.instantiate_constructor color_env con_info in
  Printf.printf "args = %d\n" (List.length fresh_args);
  Printf.printf "result = %s\n" (Print.string_of_ty fresh_result);
  [%expect {|
    args = 0
    result = color |}]
;;

(* Test type alias expansion *)

let%expect_test "unify through type alias" =
  (* type t == int; unify t with int *)
  let alias_env = extend test_env "type t == int" in
  let t_ty = Types.constr (type_id "t" alias_env) [] in
  let int_ty = Types.constr int_id [] in
  test_unify ~env:alias_env t_ty int_ty;
  [%expect {|
    Unified successfully
    LHS = t
    RHS = int |}]
;;

let%expect_test "scope escape resolved by alias expansion" =
  (* type 'a phantom == int; phantom has a higher scope than the variable,
     so update_level would trigger a scope escape. But since phantom is an
     alias for int (which has a lower scope), expansion resolves it. *)
  (* Create the variable BEFORE adding phantom, so its level is below phantom's scope *)
  let outer_var = Env.fresh_var test_env in
  let phantom_env = extend test_env "type 'a phantom == int" in
  let phantom_id = type_id "phantom" phantom_env in
  let phantom_ty = Types.constr phantom_id [ Types.constr int_id [] ] in
  test_unify ~env:phantom_env outer_var phantom_ty;
  [%expect {|
    Unified successfully
    LHS = int
    RHS = int phantom |}]
;;

(* Unit tests for copy *)

let%expect_test "copy: univar without substitution is identity" =
  let uv = Types.fresh_univar () in
  let ty = Types.Univar uv in
  let result = Unify.For_testing.copy ty in
  Printf.printf "same object: %b\n" (result == ty);
  [%expect {| same object: true |}]
;;

let%expect_test "copy: univar with substitution is replaced" =
  let uv = Types.fresh_univar () in
  let replacement = Types.constr int_id [] in
  uv.subst <- Some replacement;
  let result = Unify.For_testing.copy (Types.Univar uv) in
  uv.subst <- None;
  Printf.printf "result = %s\n" (Print.string_of_ty result);
  [%expect {| result = int |}]
;;

let%expect_test "copy: var is identity" =
  let tv = fresh_tvar () in
  let result = Unify.For_testing.copy tv in
  Printf.printf "same object: %b\n" (result == tv);
  [%expect {| same object: true |}]
;;

let%expect_test "copy: constr with unchanged args is identity" =
  let ty = Types.constr list_id [ Types.constr int_id [] ] in
  let result = Unify.For_testing.copy ty in
  Printf.printf "same object: %b\n" (result == ty);
  [%expect {| same object: true |}]
;;

let%expect_test "copy: arrow with unchanged children is identity" =
  let ty = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  let result = Unify.For_testing.copy ty in
  Printf.printf "same object: %b\n" (result == ty);
  [%expect {| same object: true |}]
;;

let%expect_test "copy: tuple with unchanged children is identity" =
  let ty = Types.Tuple [ Types.constr int_id []; Types.constr bool_id [] ] in
  let result = Unify.For_testing.copy ty in
  Printf.printf "same object: %b\n" (result == ty);
  [%expect {| same object: true |}]
;;

let%expect_test "copy: substitutes univar in nested type" =
  let uv = Types.fresh_univar () in
  uv.subst <- Some (Types.constr int_id []);
  let ty = Types.Arrow (Types.Univar uv, Types.constr bool_id []) in
  let result = Unify.For_testing.copy ty in
  uv.subst <- None;
  Printf.printf "result = %s\n" (Print.string_of_ty result);
  Printf.printf "different object: %b\n" (result != ty);
  [%expect {|
    result = int -> bool
    different object: true |}]
;;

(* Unit tests for occurs *)

let%expect_test "occurs: variable in arrow" =
  let tv = fresh_tvar () in
  test_occurs tv (Types.Arrow (tv, Types.constr int_id []));
  [%expect {| Present |}]
;;

let%expect_test "occurs: variable not present" =
  let tv = fresh_tvar () in
  test_occurs tv (Types.Arrow (Types.constr int_id [], Types.constr bool_id []));
  [%expect {| Absent |}]
;;

let%expect_test "occurs: variable in tuple" =
  let tv = fresh_tvar () in
  test_occurs tv (Types.Tuple [ Types.constr int_id []; tv ]);
  [%expect {| Present |}]
;;

let%expect_test "occurs: univar does not count" =
  let tv = fresh_tvar () in
  let uv = Types.fresh_univar () in
  test_occurs tv (Types.Arrow (Types.Univar uv, Types.constr int_id []));
  [%expect {| Absent |}]
;;

(* Environment with a phantom alias [type 'a phantom == int] for alias-
   expansion tests below. *)
let phantom_env = extend test_env "type 'a phantom == int"
let phantom_id = type_id "phantom" phantom_env

let%expect_test "occurs: phantom alias alongside univar is expanded" =
  (* occurs tv (phantom(tv) * 'u) should expand to (int * 'u) *)
  let tv = Env.fresh_var phantom_env in
  let uv = Types.fresh_univar () in
  test_occurs
    ~env:phantom_env
    tv
    (Types.Tuple [ Types.constr phantom_id [ tv ]; Types.Univar uv ]);
  [%expect {| Absent_after_expansion(int * 'a) |}]
;;

let%expect_test "occurs: phantom alias in arrow is expanded" =
  (* occurs tv (phantom(tv) -> int) should expand to (int -> int) *)
  let tv = Env.fresh_var phantom_env in
  test_occurs
    ~env:phantom_env
    tv
    (Types.Arrow (Types.constr phantom_id [ tv ], Types.constr int_id []));
  [%expect {| Absent_after_expansion(int -> int) |}]
;;

let%expect_test "occurs: phantom alias in tuple is expanded" =
  (* occurs tv (phantom(tv) * int) should expand to (int * int) *)
  let tv = Env.fresh_var phantom_env in
  test_occurs
    ~env:phantom_env
    tv
    (Types.Tuple [ Types.constr phantom_id [ tv ]; Types.constr int_id [] ]);
  [%expect {| Absent_after_expansion(int * int) |}]
;;

(* Unit tests for update_level *)

let%expect_test "update_level: lowers variable level" =
  let target = Env.fresh_type_var test_env in
  let inner = Env.enter_level test_env in
  let tvar = Env.fresh_type_var inner in
  Printf.printf "before: %b\n" (Env.bound_variable tvar test_env);
  let _ = Unify.For_testing.update_level test_env target (Types.Var tvar) in
  Printf.printf "after: %b\n" (Env.bound_variable tvar test_env);
  [%expect {|
    before: false
    after: true |}]
;;

let%expect_test "update_level: does not raise variable level" =
  let tvar = Env.fresh_type_var test_env in
  let inner = Env.enter_level test_env in
  let target = Env.fresh_type_var inner in
  let _ = Unify.For_testing.update_level test_env target (Types.Var tvar) in
  Printf.printf "still bound by test_env: %b\n" (Env.bound_variable tvar test_env);
  [%expect {| still bound by test_env: true |}]
;;

let%expect_test "update_level: skips univar" =
  let target = Env.fresh_type_var test_env in
  let uv = Types.fresh_univar () in
  (* Should not raise *)
  let _ = Unify.For_testing.update_level test_env target (Types.Univar uv) in
  Printf.printf "ok\n";
  [%expect {| ok |}]
;;

(* Minimal formula/expr for refinement tests. The formula content does
   not affect unification — refinements are structurally transparent. *)
let dummy_formula =
  let bool_ty = Types.constr bool_id [] in
  let bool_expr : Types.expr = { desc = Lit (Bool true); ty = bool_ty } in
  Types.Atom bool_expr
;;

let%expect_test "occurs: variable inside refinement body" =
  let tv = fresh_tvar () in
  let refined = Types.Refine ("v", tv, dummy_formula) in
  test_occurs tv refined;
  [%expect {| Present |}]
;;

let%expect_test "occurs: refinement on unrelated type is absent" =
  let tv = fresh_tvar () in
  let refined = Types.Refine ("v", Types.constr int_id [], dummy_formula) in
  test_occurs tv refined;
  [%expect {| Absent |}]
;;

let%expect_test "occurs: refinement over phantom alias is eliminated" =
  (* [{v : phantom(tv) | true}] — the [tv] appears inside a phantom
     alias that expands to [int], so occurs can eliminate it by
     rewriting the refinement body. *)
  let tv = Env.fresh_var phantom_env in
  let refined = Types.Refine ("v", Types.constr phantom_id [ tv ], dummy_formula) in
  test_occurs ~env:phantom_env tv refined;
  [%expect {| Absent_after_expansion({v : int | true}) |}]
;;

let%expect_test "copy: preserves refinement wrapper" =
  let uv = Types.fresh_univar () in
  uv.subst <- Some (Types.constr int_id []);
  let ty = Types.Refine ("v", Types.Univar uv, dummy_formula) in
  let result = Unify.For_testing.copy ty in
  uv.subst <- None;
  Printf.printf "result = %s\n" (Print.string_of_ty result);
  [%expect {| result = {v : int | true} |}]
;;

let%expect_test "update_level: walks through refinement" =
  let target = Env.fresh_type_var test_env in
  let inner = Env.enter_level test_env in
  let tvar = Env.fresh_type_var inner in
  let ty = Types.Refine ("v", Types.Var tvar, dummy_formula) in
  let _ = Unify.For_testing.update_level test_env target ty in
  Printf.printf "bound by test_env: %b\n" (Env.bound_variable tvar test_env);
  [%expect {| bound by test_env: true |}]
;;

let%expect_test "update_level: walks through arrow" =
  let target = Env.fresh_type_var test_env in
  let inner = Env.enter_level test_env in
  let tvar1 = Env.fresh_type_var inner in
  let tvar2 = Env.fresh_type_var inner in
  Printf.printf
    "before: %b %b\n"
    (Env.bound_variable tvar1 test_env)
    (Env.bound_variable tvar2 test_env);
  let ty = Types.Arrow (Types.Var tvar1, Types.Var tvar2) in
  let _ = Unify.For_testing.update_level test_env target ty in
  Printf.printf
    "after: %b %b\n"
    (Env.bound_variable tvar1 test_env)
    (Env.bound_variable tvar2 test_env);
  [%expect {|
    before: false false
    after: true true |}]
;;

let%expect_test "update_level: walks through tuple" =
  let target = Env.fresh_type_var test_env in
  let inner = Env.enter_level test_env in
  let tvar = Env.fresh_type_var inner in
  Printf.printf "before: %b\n" (Env.bound_variable tvar test_env);
  let ty = Types.Tuple [ Types.Var tvar; Types.constr int_id [] ] in
  let _ = Unify.For_testing.update_level test_env target ty in
  Printf.printf "after: %b\n" (Env.bound_variable tvar test_env);
  [%expect {|
    before: false
    after: true |}]
;;

(* Unit tests for expand_head *)

let%expect_test "expand_head: non-alias is unchanged" =
  let ty = Types.constr int_id [] in
  let result = Unify.expand_head test_env ty in
  Printf.printf "same: %b\n" (result == ty);
  [%expect {| same: true |}]
;;

let%expect_test "expand_head: alias is expanded" =
  let alias_env = extend test_env "type t == int" in
  let result = Unify.expand_head alias_env (Types.constr (type_id "t" alias_env) []) in
  Printf.printf "result = %s\n" (Print.string_of_ty result);
  [%expect {| result = int |}]
;;

let%expect_test "expand_head: non-constr is unchanged" =
  let ty = Types.Arrow (Types.constr int_id [], Types.constr bool_id []) in
  let result = Unify.expand_head test_env ty in
  Printf.printf "same: %b\n" (result == ty);
  [%expect {| same: true |}]
;;

(* Unit tests for env lookup by ident *)

let%expect_test "find_value by ident" =
  let env = extend test_env "val x = 42" in
  let found = Env.find_value (value_ident "x" env) env in
  Printf.printf "found: %s\n" (Print.string_of_ty found.scheme.body);
  [%expect {| found: int |}]
;;

let%expect_test "find_value_opt by ident" =
  let env = extend test_env "val x = 42" in
  let found = Env.find_value_opt (value_ident "x" env) env in
  (match found with
   | Some v -> Printf.printf "found: %s\n" (Print.string_of_ty v.scheme.body)
   | None -> Printf.printf "not found\n");
  [%expect {| found: int |}]
;;

let%expect_test "find_constructor by ident" =
  let env = extend test_env "type foo_t = Foo of int" in
  let found = Env.find_constructor (con_ident "Foo" env) env in
  Printf.printf
    "found args: %s\n"
    (match found.args with
     | [] -> "none"
     | tys -> String.concat ", " (List.map Print.string_of_ty tys));
  [%expect {| found args: int |}]
;;

(* Tests for unification after alias expansion.
   Uses parameterised aliases [type 'a t1 == 'a] and [type 'a t2 == 'a] so
   that passing a specific [Var]/[Univar] as an argument gives an alias
   that expands to that value, plus a nullary [type t_int == int] for the
   int-alias cases. *)

let alias_expand_env =
  extend
    test_env
    {|
      type 'a t1 == 'a
      type 'a t2 == 'a
      type t_int == int
    |}
;;

let t1_id = type_id "t1" alias_expand_env
let t2_id = type_id "t2" alias_expand_env
let t_int_id = type_id "t_int" alias_expand_env

let%expect_test "unify aliases expanding to same variable" =
  (* Both aliases expand to the same type variable.
     After expansion, we get Var vs Var with the same id. *)
  let tv = Env.fresh_var alias_expand_env in
  let ty1 = Types.constr t1_id [ tv ] in
  let ty2 = Types.constr t2_id [ tv ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unified successfully
    LHS = 'a t1
    RHS = 'a t2 |}]
;;

let%expect_test "unify aliases expanding to different variables" =
  (* Aliases expanding to different variables.
     After expansion, we get Var vs Var with different ids → unify_var. *)
  let tv1 = Env.fresh_var alias_expand_env in
  let tv2 = Env.fresh_var alias_expand_env in
  let ty1 = Types.constr t1_id [ tv1 ] in
  let ty2 = Types.constr t2_id [ tv2 ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unified successfully
    LHS = 'a t1
    RHS = 'a t2 |}]
;;

let%expect_test "unify alias expanding to variable with concrete type" =
  (* Alias expanding to a Var, other side is a non-alias Constr.
     After expansion: Var vs Constr → unify_var. *)
  let tv = Env.fresh_var alias_expand_env in
  let ty1 = Types.constr t1_id [ tv ] in
  let ty2 = Types.constr int_id [] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unified successfully
    LHS = int t1
    RHS = int |}]
;;

let%expect_test "unify aliases expanding to same univar" =
  (* Aliases sharing the same univar in their expansion.
     After expansion: Univar vs Univar with same uid → success. *)
  let uv = Types.fresh_univar () in
  let ty1 = Types.constr t1_id [ Types.Univar uv ] in
  let ty2 = Types.constr t2_id [ Types.Univar uv ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unified successfully
    LHS = 'a t1
    RHS = 'a t2 |}]
;;

let%expect_test "unify aliases expanding to different univars" =
  (* Two aliases expanding to different univars → mismatch error. *)
  let uv1 = Types.fresh_univar () in
  let uv2 = Types.fresh_univar () in
  let ty1 = Types.constr t1_id [ Types.Univar uv1 ] in
  let ty2 = Types.constr t2_id [ Types.Univar uv2 ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify 'a with 'b |}]
;;

let%expect_test "unify alias expanding to univar with non-univar (left)" =
  (* Left expands to Univar, right expands to int → Univar _, _ mismatch. *)
  let uv = Types.fresh_univar () in
  let ty1 = Types.constr t1_id [ Types.Univar uv ] in
  let ty2 = Types.constr t_int_id [] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify 'a with int |}]
;;

let%expect_test "unify concrete alias with alias expanding to variable" =
  (* Left expands to int (concrete), right expands to a Var → _, Var case. *)
  let tv = Env.fresh_var alias_expand_env in
  let ty1 = Types.constr t_int_id [] in
  let ty2 = Types.constr t1_id [ tv ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unified successfully
    LHS = t_int
    RHS = int t1 |}]
;;

let%expect_test "unify non-univar alias with alias expanding to univar (right)" =
  (* Left expands to int, right expands to Univar → _, Univar mismatch. *)
  let uv = Types.fresh_univar () in
  let ty1 = Types.constr t_int_id [] in
  let ty2 = Types.constr t1_id [ Types.Univar uv ] in
  test_unify ~env:alias_expand_env ty1 ty2;
  [%expect {|
    Unification error: Type mismatch
    Cannot unify int with 'a |}]
;;
