(** Expression type inference *)

(** Check if an expression is a syntactic value (for value restriction) *)
let rec is_value (e : Ast.expr) =
  match e with
  | Var _ | Lit _ | Fun _ -> true
  | Con (_, None) -> true
  | Con (_, Some arg) -> is_value arg.value
  | Tuple es -> List.for_all (fun e -> is_value e.Ast.value) es
  | _ -> false
;;

(** Add pattern bindings to the environment *)
let add_pattern_bindings env bindings =
  List.fold_left
    (fun env (info : string Env.value_info) ->
      let _resolved, env = Env.add_value info env in
      env)
    env
    bindings
;;

(** Infer the type of an expression *)
let rec infer_expr env (expr : Ast.expr Ast.located) : Types.ty =
  let loc = expr.loc in
  match expr.value with
  | Var name ->
    (match Env.lookup_value name env with
     | Some info -> Unify.instantiate env info.value_scheme
     | None -> Infer_error.type_error loc (Printf.sprintf "Undefined variable: %s" name))
  | Lit (Int _) -> Infer_pattern.lookup_type_by_name env "int"
  | Lit (Bool _) -> Infer_pattern.lookup_type_by_name env "bool"
  | Lit Unit -> Infer_pattern.lookup_type_by_name env "unit"
  | Fun (pat, body) ->
    let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
    let env' = add_pattern_bindings env bindings in
    let body_ty = infer_expr env' body in
    Types.Arrow (pat_ty, body_ty)
  | App (func, arg) ->
    let func_ty = infer_expr env func in
    let arg_ty = infer_expr env arg in
    let result_ty = Env.fresh_var env in
    (try Unify.unify env func_ty (Types.Arrow (arg_ty, result_ty)) with
     | Unify.Unification_error (_ty1, _ty2, msg) ->
       if String.length msg > 0 && msg.[0] = 'O' (* Occurs check *)
       then Infer_error.type_error loc msg
       else (
         let func_ty_repr = Types.repr func_ty in
         match func_ty_repr with
         | Types.Arrow _ ->
           Infer_error.type_error loc (Printf.sprintf "Type mismatch: %s" msg)
         | _ ->
           Infer_error.type_error
             loc
             (Printf.sprintf
                "Cannot apply non-function type %s"
                (Print.string_of_ty func_ty))));
    result_ty
  | Let (pat, params, e1, e2) ->
    let e1 =
      match params with
      | [] -> e1
      | _ -> Infer_type_decl.desugar_fun_params params e1
    in
    let inner_env = Env.enter_level env in
    let e1_ty = infer_expr inner_env e1 in
    let can_generalize = is_value e1.Ast.value in
    (* CR: As with top-level declarations, this approach to
       generalization is more complicated than it should be. See
       the CR in infer_program.ml. *)
    let env' =
      match pat.Ast.value with
      | Ast.Var name ->
        let scheme =
          if can_generalize
          then Unify.generalize env e1_ty
          else { Types.quantified = []; body = e1_ty }
        in
        let _info, env =
          Env.add_value { value_ident = name; value_scheme = scheme } env
        in
        env
      | _ ->
        let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
        unify_expr env loc pat_ty e1_ty;
        (* CR: Calls to unify before generalize should use the
           [inner_ env] *)
        List.fold_left
          (fun env (info : string Env.value_info) ->
            let ty = info.value_scheme.body in
            let binding_scheme =
              if can_generalize
              then Unify.generalize env ty
              else { Types.quantified = []; body = ty }
            in
            let _resolved, env =
              Env.add_value
                { value_ident = info.value_ident; value_scheme = binding_scheme }
                env
            in
            env)
          env
          bindings
    in
    infer_expr env' e2
  | Let_rec (name, params, e1, e2) ->
    let e1 =
      match params with
      | [] -> e1
      | _ -> Infer_type_decl.desugar_fun_params params e1
    in
    let tv = Env.fresh_var env in
    let rec_info, env' =
      Env.add_value
        { value_ident = name; value_scheme = { Types.quantified = []; body = tv } }
        env
    in
    let inner_env = Env.enter_level env' in
    let e1_ty = infer_expr inner_env e1 in
    unify_expr inner_env loc tv e1_ty;
    let gen_scheme =
      if is_value e1.value
      then Unify.generalize env tv
      else { Types.quantified = []; body = tv }
    in
    let env'' =
      Env.set_value { value_ident = rec_info.value_ident; value_scheme = gen_scheme } env
    in
    infer_expr env'' e2
  | Tuple es ->
    let tys = List.map (infer_expr env) es in
    Types.Tuple tys
  | Con (name, arg) ->
    (match Env.lookup_constructor name env with
     | None ->
       Infer_error.type_error loc (Printf.sprintf "Undefined constructor: %s" name)
     | Some con_info ->
       let fresh_arg, fresh_result = Infer_pattern.instantiate_constructor env con_info in
       (match fresh_arg, arg with
        | None, None -> fresh_result
        | Some fa, Some arg_expr ->
          let arg_ty = infer_expr env arg_expr in
          unify_expr env loc fa arg_ty;
          fresh_result
        | None, Some _ ->
          Infer_error.type_error
            loc
            (Printf.sprintf "Constructor %s does not take an argument" name)
        | Some _, None ->
          (* Return as a function type *)
          Unify.instantiate env con_info.con_scheme))
  | If (cond, then_e, else_e) ->
    let cond_ty = infer_expr env cond in
    let bool_ty = Infer_pattern.lookup_type_by_name env "bool" in
    unify_expr env cond.loc cond_ty bool_ty;
    let then_ty = infer_expr env then_e in
    let else_ty = infer_expr env else_e in
    (try Unify.unify env then_ty else_ty with
     | Unify.Unification_error (_ty1, _ty2, _msg) ->
       Infer_error.type_error
         loc
         (Printf.sprintf
            "If branches have different types: %s and %s"
            (Print.string_of_ty then_ty)
            (Print.string_of_ty else_ty)));
    then_ty
  | Constraint (e, te) ->
    let ty = infer_expr env e in
    let tvar_map = Infer_type_expr.collect_tvars_from_type_expr env te in
    let expected = Infer_type_expr.type_expr_to_ty env tvar_map te in
    unify_expr env loc ty expected;
    ty
  | Match (scrutinee, cases) ->
    let scrut_ty = infer_expr env scrutinee in
    let result_ty = Env.fresh_var env in
    List.iter
      (fun (pat, body) ->
        let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
        (try Unify.unify env scrut_ty pat_ty with
         | Unify.Unification_error (_ty1, _ty2, _msg) ->
           Infer_error.type_error
             pat.loc
             (Printf.sprintf
                "Pattern type %s doesn't match scrutinee type %s"
                (Print.string_of_ty pat_ty)
                (Print.string_of_ty scrut_ty)));
        let env' = add_pattern_bindings env bindings in
        let body_ty = infer_expr env' body in
        unify_expr env body.loc result_ty body_ty)
      cases;
    result_ty

and unify_expr env loc t1 t2 =
  try Unify.unify env t1 t2 with
  | Unify.Unification_error (ty1, ty2, msg) ->
    Infer_error.type_error
      loc
      (Printf.sprintf
         "%s: Cannot unify %s with %s"
         msg
         (Print.string_of_ty ty1)
         (Print.string_of_ty ty2))

and lookup_binding_ty name bindings default_ty =
  match
    List.find_opt (fun (info : string Env.value_info) -> info.value_ident = name) bindings
  with
  | Some info -> info.value_scheme.body
  | None -> default_ty
;;
