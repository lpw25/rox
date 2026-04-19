(** Expression type inference *)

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
  | Con (_, None) -> true
  | Con (_, Some arg) -> is_value arg.value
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

(** Add pattern bindings to the environment *)
let add_pattern_bindings env bindings =
  List.fold_left
    (fun env (name, ty) ->
      let _, env =
        Env.add_value { value_ident = name; value_scheme = Types.mono ty } env
      in
      env)
    env
    bindings
;;

(** Infer the type of a function with multiple parameters *)
let rec infer_fun env params body =
  match params with
  | [] -> infer_expr env body
  | pat :: rest ->
    let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
    Exhaustive.check env pat.loc pat_ty [ pat ];
    let env = add_pattern_bindings env bindings in
    let result_ty = infer_fun env rest body in
    Types.Arrow (pat_ty, result_ty)

(** Infer the type of an expression *)
and infer_expr env (expr : Ast.expr Ast.located) : Types.ty =
  let loc = expr.loc in
  match expr.value with
  | Var name ->
    (match Env.lookup_value name env with
     | Some info -> Unify.instantiate env info.value_scheme
     | None ->
       raise (Infer_error.type_error loc (Printf.sprintf "Undefined variable: %s" name)))
  | Lit (Int _) -> Infer_pattern.lookup_type_by_name env "int"
  | Lit (Bool _) -> Infer_pattern.lookup_type_by_name env "bool"
  | Lit Unit -> Infer_pattern.lookup_type_by_name env "unit"
  | Fun (pat, body) ->
    let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
    Exhaustive.check env pat.loc pat_ty [ pat ];
    let env = add_pattern_bindings env bindings in
    let body_ty = infer_expr env body in
    Types.Arrow (pat_ty, body_ty)
  | App (func, arg) ->
    let func_ty = infer_expr env func in
    let arg_ty = infer_expr env arg in
    let result_ty = Env.fresh_var env in
    (try Unify.unify env func_ty (Types.Arrow (arg_ty, result_ty)) with
     | Unify.Unification_error (_ty1, _ty2, msg) ->
       if String.length msg > 0 && msg.[0] = 'O' (* Occurs check *)
       then raise (Infer_error.type_error loc msg)
       else (
         let func_ty_repr = Types.repr func_ty in
         match func_ty_repr with
         | Types.Arrow _ ->
           raise (Infer_error.type_error loc (Printf.sprintf "Type mismatch: %s" msg))
         | _ ->
           raise
             (Infer_error.type_error
                loc
                (Printf.sprintf
                   "Cannot apply non-function type %s"
                   (Print.string_of_ty func_ty)))));
    result_ty
  | Let (pat, params, e1, e2) ->
    let inner_env = Env.enter_level env in
    let e1_ty = infer_fun inner_env params e1 in
    let can_generalize = params <> [] || is_value e1.Ast.value in
    let pat_ty, bindings = Infer_pattern.infer_pattern inner_env pat in
    unify_expr inner_env loc pat_ty e1_ty;
    Exhaustive.check inner_env pat.loc pat_ty [ pat ];
    (* Generalize the expression type once — this mutates all inner
       type variables into univars via bindings. The pattern binding
       types share these variables, so they'll contain the same univars. *)
    let expr_scheme =
      if can_generalize then Unify.generalize env e1_ty else Types.mono e1_ty
    in
    let env =
      List.fold_left
        (fun env (name, ty) ->
          let binding_scheme = Types.poly expr_scheme.quantified ty in
          let _, env =
            Env.add_value { value_ident = name; value_scheme = binding_scheme } env
          in
          env)
        env
        bindings
    in
    infer_expr env e2
  | Let_rec (name, params, e1, e2) ->
    if params = [] && not (is_fun e1.value)
    then raise (Infer_error.type_error e1.loc "Recursive definitions must be functions");
    let tv = Env.fresh_var env in
    let rec_info, inner_env =
      Env.add_value { value_ident = name; value_scheme = Types.mono tv } env
    in
    let inner_env = Env.enter_level inner_env in
    let e1_ty = infer_fun inner_env params e1 in
    unify_expr inner_env loc tv e1_ty;
    let gen_scheme = Unify.generalize env tv in
    let env =
      Env.set_value { value_ident = rec_info.value_ident; value_scheme = gen_scheme } env
    in
    infer_expr env e2
  | Tuple es ->
    let tys = List.map (infer_expr env) es in
    Types.Tuple tys
  | Con (name, arg) ->
    (match Env.lookup_constructor name env with
     | None ->
       raise
         (Infer_error.type_error loc (Printf.sprintf "Undefined constructor: %s" name))
     | Some con_info ->
       let fresh_arg, fresh_result = Unify.instantiate_constructor env con_info in
       (match fresh_arg, arg with
        | None, None -> fresh_result
        | Some fa, Some arg_expr ->
          let arg_ty = infer_expr env arg_expr in
          unify_expr env loc fa arg_ty;
          fresh_result
        | None, Some _ ->
          raise
            (Infer_error.type_error
               loc
               (Printf.sprintf "Constructor %s does not take an argument" name))
        | Some _, None ->
          raise
            (Infer_error.type_error
               loc
               (Printf.sprintf "Constructor %s requires an argument" name))))
  | If (cond, then_e, else_e) ->
    let cond_ty = infer_expr env cond in
    let bool_ty = Infer_pattern.lookup_type_by_name env "bool" in
    unify_expr env cond.loc cond_ty bool_ty;
    let then_ty = infer_expr env then_e in
    let else_ty = infer_expr env else_e in
    (try Unify.unify env then_ty else_ty with
     | Unify.Unification_error (_ty1, _ty2, _msg) ->
       raise
         (Infer_error.type_error
            loc
            (Printf.sprintf
               "If branches have different types: %s and %s"
               (Print.string_of_ty then_ty)
               (Print.string_of_ty else_ty))));
    then_ty
  | Constraint (e, te) ->
    let ty = infer_expr env e in
    let expected = Infer_type_expr.infer_type_scheme env te in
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
           raise
             (Infer_error.type_error
                pat.loc
                (Printf.sprintf
                   "Pattern type %s doesn't match scrutinee type %s"
                   (Print.string_of_ty pat_ty)
                   (Print.string_of_ty scrut_ty))));
        let body_env = add_pattern_bindings env bindings in
        let body_ty = infer_expr body_env body in
        unify_expr env body.loc result_ty body_ty)
      cases;
    Exhaustive.check env loc scrut_ty (List.map fst cases);
    result_ty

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
