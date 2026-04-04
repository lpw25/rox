(** Top-level program type inference *)

(** Infer types for a program (list of declarations) *)
let infer_program (program : Ast.program) : Type_env.t =
  (* Reset type variable counter for consistent output *)
  Types.reset_type_var_counter ();
  Types.reset_level ();
  Ident.reset_counters ();
  let env = Predef.initial_env () in
  List.fold_left (fun env decl ->
    match decl with
    | Ast.Type td ->
      Infer_type_decl.process_type_decl env td
    | Ast.Val (pat, expr) ->
      Types.enter_level ();
      let expr_ty = Infer_expr.infer_expr env expr in
      Types.exit_level ();
      let can_generalize = Infer_expr.is_value expr.Ast.value in
      (match pat.Ast.value with
       | Ast.Var name ->
         let scheme =
           if can_generalize
           then Unify.generalize (Types.get_current_level ()) expr_ty
           else { Types.quantified = []; body = expr_ty }
         in
         let (_info, env) =
           Type_env.add_value { value_ident = name; value_scheme = scheme } env
         in
         Type_env.add_user_binding name scheme.body env
       | Ast.Any ->
         Type_env.add_user_binding "_" expr_ty env
       | _ ->
         let (pat_ty, bindings) = Infer_pattern.infer_pattern env pat in
         Infer_expr.unify_expr expr.loc pat_ty expr_ty;
         List.fold_left
           (fun env (info : string Type_env.value_info) ->
             let ty = Infer_expr.lookup_binding_ty info.value_ident bindings expr_ty in
             let binding_scheme =
               if can_generalize
               then Unify.generalize (Types.get_current_level ()) ty
               else { Types.quantified = []; body = ty }
             in
             let (_resolved, env) =
               Type_env.add_value
                 { value_ident = info.value_ident; value_scheme = binding_scheme }
                 env
             in
             Type_env.add_user_binding info.value_ident binding_scheme.body env)
           env bindings)
    | Ast.Val_fun (name, params, body) ->
      let desugared = Infer_type_decl.desugar_fun_params params body in
      Types.enter_level ();
      let expr_ty = Infer_expr.infer_expr env desugared in
      Types.exit_level ();
      let gen_scheme = Unify.generalize (Types.get_current_level ()) expr_ty in
      let (_info, env) =
        Type_env.add_value { value_ident = name; value_scheme = gen_scheme } env
      in
      Type_env.add_user_binding name gen_scheme.body env
    | Ast.Val_rec (name, params, body) ->
      let tv = Types.fresh_var () in
      let (rec_info, env') =
        Type_env.add_value
          { value_ident = name; value_scheme = { Types.quantified = []; body = tv } }
          env
      in
      let desugared = Infer_type_decl.desugar_fun_params params body in
      Types.enter_level ();
      let expr_ty = Infer_expr.infer_expr env' desugared in
      Types.exit_level ();
      Infer_expr.unify_expr body.loc tv expr_ty;
      let gen_scheme =
        if params <> [] || Infer_expr.is_value desugared.value
        then Unify.generalize (Types.get_current_level ()) tv
        else { Types.quantified = []; body = tv }
      in
      let env =
        Type_env.set_value
          { value_ident = rec_info.value_ident; value_scheme = gen_scheme }
          env
      in
      Type_env.add_user_binding name gen_scheme.body env
  ) env program
;;
