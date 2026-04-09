(** Top-level program type inference *)

(** Infer types for a program (list of declarations) *)
let infer_program (program : Ast.program) : Env.t =
  (* Reset type variable counter for consistent output *)
  Types.reset_type_var_counter ();
  Ident.reset_counters ();
  let env = Predef.initial_env () in
  List.fold_left
    (fun env decl ->
      match decl with
      | Ast.Type td -> Infer_type_decl.process_type_decl env td
      | Ast.Val vd ->
        (match vd.value with
         | Ast.Val_fun { val_rec = true; val_name; val_params; val_body } ->
           let tv = Env.fresh_var env in
           let rec_info, rec_env =
             Env.add_value { value_ident = val_name; value_scheme = Types.mono tv } env
           in
           let inner_env = Env.enter_level rec_env in
           let expr_ty = Infer_expr.infer_fun inner_env val_params val_body in
           Infer_expr.unify_expr inner_env val_body.loc tv expr_ty;
           if val_params = [] && not (Infer_expr.is_value val_body.value)
           then
             Infer_error.type_error val_body.loc "Recursive definitions must be functions";
           let gen_scheme = Unify.generalize env tv in
           let env =
             Env.set_value
               { value_ident = rec_info.value_ident; value_scheme = gen_scheme }
               env
           in
           Env.add_user_binding val_name gen_scheme env
         | Ast.Val_fun { val_rec = false; val_name; val_params; val_body } ->
           let inner_env = Env.enter_level env in
           let ty = Infer_expr.infer_fun inner_env val_params val_body in
           let can_generalize = val_params <> [] || Infer_expr.is_value val_body.value in
           let scheme =
             if can_generalize then Unify.generalize env ty else Types.mono ty in
           let _, env =
             Env.add_value { value_ident = val_name; value_scheme = scheme } env
           in
           Env.add_user_binding val_name gen_scheme env
         | Ast.Val_bind { val_pat; val_body } ->
           let inner_env = Env.enter_level env in
           let expr_ty = Infer_expr.infer_expr inner_env val_body in
           let can_generalize = Infer_expr.is_value val_body.value in
           let pat_ty, bindings = Infer_pattern.infer_pattern inner_env val_pat in
           Infer_expr.unify_expr inner_env val_pat.loc pat_ty expr_ty;
           (* CR: This still isn't right. Each generalized type variable
              will only appear in one of the bindings. There should be
              a test that demonstrates this. *)
           let env =
             List.fold_left
               (fun env (name, ty) ->
                 let binding_scheme =
                   if can_generalize then Unify.generalize env ty else Types.mono ty
                 in
                 let _, env =
                   Env.add_value { value_ident = name; value_scheme = binding_scheme } env
                 in
                 Env.add_user_binding name binding_scheme env)
               env
               bindings
           in
           (* CR: This generalization code still isn't quite right. See
              the CR for ordinary lets in infer_expr.ml. Add a test for
              the same issue with top-level value definitions too. *)
           if bindings = [] then Env.add_user_binding "_" expr_ty env else env))
    env
    program
;;
