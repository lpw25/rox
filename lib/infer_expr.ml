(** Expression type inference. Produces the type-annotated syntax tree
    ([Typed_ast]); [Sem_elab] later translates that into the semantic
    form without re-checking anything. *)

(** Check if an expression is syntactically a function (for the restriction
    that recursive bindings with no explicit parameters must bind a
    function literal). *)
let rec is_fun (e : Ast.expr) =
  match e with
  | Fun _ -> true
  | Constraint (e, _) -> is_fun e.value
  | _ -> false
;;

(** Check if an expression is a syntactic value (for value restriction) *)
let rec is_value (e : Ast.expr) =
  match e with
  | Var _ | Lit _ | Fun _ -> true
  | Con (_, args) -> List.for_all (fun e -> is_value e.Ast.value) args
  | Tuple es -> List.for_all (fun e -> is_value e.Ast.value) es
  | Constraint (e, _) -> is_value e.value
  | Let (_, params, def, body) ->
    (params <> [] || is_value def.value) && is_value body.value
  | Let_rec (_, _, _, body) -> is_value body.value
  | If (_, then_e, else_e) -> is_value then_e.value && is_value else_e.value
  | Match (scrutinee, cases) ->
    is_value scrutinee.value
    && List.for_all (fun (_, (body : Ast.expr Ast.located)) -> is_value body.value) cases
  | App _ -> false
;;

(** Infer a parameter list and body, as in the [fun]/[let f x y = e]
    sugar. Returns the typed parameters, the typed body, and the
    resulting function type (arrows over the parameter types). *)
let rec infer_fun env params body : Typed_ast.pattern list * Typed_ast.expr * Types.ty =
  match params with
  | [] ->
    let body_t = infer_expr env body in
    [], body_t, body_t.ty
  | (pat : Ast.pattern Ast.located) :: rest ->
    let pat_t, env = Infer_pattern.infer_pattern env pat in
    Exhaustive.check env pat.loc pat_t.pat_ty [ pat ];
    let rest_t, body_t, rest_ty = infer_fun env rest body in
    pat_t :: rest_t, body_t, Types.Arrow (pat_t.pat_ty, rest_ty)

(** Infer the type of an expression *)
and infer_expr env (expr : Ast.expr Ast.located) : Typed_ast.expr =
  let loc = expr.loc in
  match expr.value with
  | Var name ->
    (match Env.lookup_value name env with
     | Some info ->
       let ty = Unify.instantiate env info.scheme in
       { desc = Var info.ident; ty; loc }
     | None ->
       raise (Infer_error.type_error loc (Printf.sprintf "Undefined variable: %s" name)))
  | Lit (Int _ as l) -> { desc = Lit l; ty = Types.constr Env.int_ident []; loc }
  | Lit (Bool _ as l) -> { desc = Lit l; ty = Types.constr Env.bool_ident []; loc }
  | Lit (Unit as l) -> { desc = Lit l; ty = Types.constr Env.unit_ident []; loc }
  | Fun (pat, body) ->
    let pat_t, env = Infer_pattern.infer_pattern env pat in
    Exhaustive.check env pat.loc pat_t.pat_ty [ pat ];
    let body_t = infer_expr env body in
    { desc = Fun (pat_t, body_t); ty = Types.Arrow (pat_t.pat_ty, body_t.ty); loc }
  | App (func, arg) ->
    let func_t = infer_expr env func in
    let arg_t = infer_expr env arg in
    let result_ty = Env.fresh_var env in
    (try Unify.unify env func_t.ty (Types.Arrow (arg_t.ty, result_ty)) with
     | Unify.Unification_error (_ty1, _ty2, msg) ->
       if String.length msg > 0 && msg.[0] = 'O' (* Occurs check *)
       then raise (Infer_error.type_error loc msg)
       else (
         match Types.strip_refine func_t.ty with
         | Types.Arrow _ ->
           raise (Infer_error.type_error loc (Printf.sprintf "Type mismatch: %s" msg))
         | _ ->
           raise
             (Infer_error.type_error
                loc
                (Printf.sprintf
                   "Cannot apply non-function type %s"
                   (Print.string_of_ty func_t.ty)))));
    { desc = App (func_t, arg_t); ty = result_ty; loc }
  | Let (pat, params, e1, e2) ->
    let inner_env = Env.enter_level env in
    let params_t, e1_t, e1_ty = infer_fun inner_env params e1 in
    let can_generalize = params <> [] || is_value e1.Ast.value in
    let pat_t, _ = Infer_pattern.infer_pattern inner_env pat in
    unify_expr inner_env loc pat_t.pat_ty e1_ty;
    Exhaustive.check inner_env pat.loc pat_t.pat_ty [ pat ];
    (* Generalize the expression type once — this mutates all inner
       type variables into univars via bindings. The pattern binding
       types share these variables, so they'll contain the same univars.
       Each rebinding enters a level, as [Env.add_value] would: when the
       binding is not generalized its type still contains inner-level
       variables, and unifications in the body must run at a level that
       covers them. *)
    let expr_scheme =
      if can_generalize then Unify.generalize env e1_ty else Types.mono e1_ty
    in
    let env =
      List.fold_left
        (fun env (ident, ty) ->
          let scheme = Types.poly expr_scheme.quantified ty in
          Env.set_value { ident; scheme } (Env.enter_level env))
        env
        (Infer_pattern.pattern_bindings pat_t)
    in
    let e2_t = infer_expr env e2 in
    { desc = Let (pat_t, params_t, e1_t, e2_t); ty = e2_t.ty; loc }
  | Let_rec (name, params, e1, e2) ->
    if params = [] && not (is_fun e1.value)
    then raise (Infer_error.type_error e1.loc "Recursive definitions must be functions");
    let tv = Env.fresh_var env in
    let rec_info, inner_env =
      Env.add_value { ident = name; scheme = Types.mono tv } env
    in
    let inner_env = Env.enter_level inner_env in
    let params_t, e1_t, e1_ty = infer_fun inner_env params e1 in
    unify_expr inner_env loc tv e1_ty;
    let gen_scheme = Unify.generalize env tv in
    let env = Env.set_value { ident = rec_info.ident; scheme = gen_scheme } env in
    let e2_t = infer_expr env e2 in
    { desc = Let_rec (rec_info.ident, params_t, e1_t, e2_t); ty = e2_t.ty; loc }
  | Tuple es ->
    let es_t = List.map (infer_expr env) es in
    let tys = List.map (fun (e : Typed_ast.expr) -> e.ty) es_t in
    { desc = Tuple es_t; ty = Types.Tuple tys; loc }
  | Con (name, args) ->
    (match Env.lookup_constructor name env with
     | None ->
       raise
         (Infer_error.type_error loc (Printf.sprintf "Undefined constructor: %s" name))
     | Some con_info ->
       let fresh_args, fresh_result = Unify.instantiate_constructor env con_info in
       let expected = List.length fresh_args in
       let got = List.length args in
       if expected <> got
       then
         raise
           (Infer_error.type_error
              loc
              (Printf.sprintf
                 "Constructor %s expects %d argument%s but got %d"
                 name
                 expected
                 (if expected = 1 then "" else "s")
                 got));
       let args_t =
         List.map2
           (fun arg_expr fa ->
             let arg_t = infer_expr env arg_expr in
             unify_expr env loc fa arg_t.Typed_ast.ty;
             arg_t)
           args
           fresh_args
       in
       { desc = Con (con_info.ident, args_t); ty = fresh_result; loc })
  | If (cond, then_e, else_e) ->
    let cond_t = infer_expr env cond in
    let bool_ty = Types.constr Env.bool_ident [] in
    unify_expr env cond.loc cond_t.ty bool_ty;
    let then_t = infer_expr env then_e in
    let else_t = infer_expr env else_e in
    (try Unify.unify env then_t.ty else_t.ty with
     | Unify.Unification_error (_ty1, _ty2, _msg) ->
       raise
         (Infer_error.type_error
            loc
            (Printf.sprintf
               "If branches have different types: %s and %s"
               (Print.string_of_ty then_t.ty)
               (Print.string_of_ty else_t.ty))));
    { desc = If (cond_t, then_t, else_t); ty = then_t.ty; loc }
  | Constraint (e, te) ->
    let e_t = infer_expr env e in
    let expected = Infer_type_expr.infer_type_scheme env te in
    unify_expr env loc e_t.ty expected;
    { desc = Constraint (e_t, expected); ty = e_t.ty; loc }
  | Match (scrutinee, cases) ->
    let scrut_t = infer_expr env scrutinee in
    let result_ty = Env.fresh_var env in
    let cases_t =
      List.map
        (fun (pat, body) ->
          let pat_t, body_env = Infer_pattern.infer_pattern env pat in
          (try Unify.unify env scrut_t.ty pat_t.pat_ty with
           | Unify.Unification_error (_ty1, _ty2, _msg) ->
             raise
               (Infer_error.type_error
                  pat.Ast.loc
                  (Printf.sprintf
                     "Pattern type %s doesn't match scrutinee type %s"
                     (Print.string_of_ty pat_t.pat_ty)
                     (Print.string_of_ty scrut_t.ty))));
          let body_t = infer_expr body_env body in
          unify_expr env body.Ast.loc result_ty body_t.ty;
          pat_t, body_t)
        cases
    in
    Exhaustive.check env loc scrut_t.ty (List.map fst cases);
    { desc = Match (scrut_t, cases_t); ty = result_ty; loc }

and unify_expr env loc t1 t2 =
  try Unify.unify env t1 t2 with
  | Unify.Unification_error (ty1, ty2, msg) ->
    raise
      (Infer_error.type_error
         loc
         (Printf.sprintf
            "%s: Cannot unify %s with %s"
            msg
            (Print.string_of_ty ty1)
            (Print.string_of_ty ty2)))
;;

(** Infer a refinement-predicate formula. Atoms are required to have
    type [bool]; the two sides of [Eq] must unify. *)
let rec infer_formula env (f : Ast.formula Ast.located) : Typed_ast.formula =
  match f.value with
  | Atom e ->
    let e_t = infer_expr env e in
    let bool_ty = Types.constr Env.bool_ident [] in
    unify_expr env e.loc e_t.ty bool_ty;
    Atom e_t
  | Eq (l, r) ->
    let l_t = infer_expr env l in
    let r_t = infer_expr env r in
    (try Unify.unify env l_t.ty r_t.ty with
     | Unify.Unification_error _ ->
       raise
         (Infer_error.type_error
            f.loc
            (Printf.sprintf
               "Equality operands have different types: %s and %s"
               (Print.string_of_ty l_t.ty)
               (Print.string_of_ty r_t.ty))));
    Eq (l_t, r_t)
  | And (f1, f2) -> And (infer_formula env f1, infer_formula env f2)
  | Or (f1, f2) -> Or (infer_formula env f1, infer_formula env f2)
  | Not f -> Not (infer_formula env f)
  | Implies (f1, f2) -> Implies (infer_formula env f1, infer_formula env f2)
;;
