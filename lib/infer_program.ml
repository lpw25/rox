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
      | Ast.Val (pat, expr) ->
        let inner_env = Env.enter_level env in
        let expr_ty = Infer_expr.infer_expr inner_env expr in
        let can_generalize = Infer_expr.is_value expr.Ast.value in
        (* CR: This approach to generalizing things is more complicated
           than it needs to be. Instead we can just type both the
           expression and the pattern, then unify the types of both, and
           then generalize (if the expression is a value). This works
           correctly in all cases. This requires adjusting the
           [infer_patter] function to return a list of [string] and
           [type_expr] bindings, which we will generalize here and turn
           into actual bindings to add to the environment. *)
        (match pat.Ast.value with
         | Ast.Var name ->
           let scheme =
             if can_generalize
             then Unify.generalize env expr_ty
             else { Types.quantified = []; body = expr_ty }
           in
           let _info, env =
             Env.add_value { value_ident = name; value_scheme = scheme } env
           in
           Env.add_user_binding name scheme.body env
         | Ast.Any -> Env.add_user_binding "_" expr_ty env
         | _ ->
           let pat_ty, bindings = Infer_pattern.infer_pattern env pat in
           Infer_expr.unify_expr env expr.loc pat_ty expr_ty;
           (* CR: Calls to unify before generalize should use the
              [inner_ env] *)
           List.fold_left
             (fun env (info : string Env.value_info) ->
               let ty = Infer_expr.lookup_binding_ty info.value_ident bindings expr_ty in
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
               Env.add_user_binding info.value_ident binding_scheme.body env)
             env
             bindings)
      | Ast.Val_fun (name, params, body) ->
        let desugared = Infer_type_decl.desugar_fun_params params body in
        let inner_env = Env.enter_level env in
        let expr_ty = Infer_expr.infer_expr inner_env desugared in
        let gen_scheme = Unify.generalize env expr_ty in
        let _info, env =
          Env.add_value { value_ident = name; value_scheme = gen_scheme } env
        in
        Env.add_user_binding name gen_scheme.body env
      | Ast.Val_rec (name, params, body) ->
        let tv = Env.fresh_var env in
        let rec_info, env' =
          Env.add_value
            { value_ident = name; value_scheme = { Types.quantified = []; body = tv } }
            env
          (* CR: There should be a smart constructor for building a
             scheme from a type, and it should be used here. *)
        in
        let desugared = Infer_type_decl.desugar_fun_params params body in
        let inner_env = Env.enter_level env' in
        let expr_ty = Infer_expr.infer_expr inner_env desugared in
        Infer_expr.unify_expr inner_env body.loc tv expr_ty;
        let gen_scheme =
          if params <> [] || Infer_expr.is_value desugared.value
          then Unify.generalize env tv
          else { Types.quantified = []; body = tv }
        in
        let env =
          Env.set_value
            { value_ident = rec_info.value_ident; value_scheme = gen_scheme }
            env
        in
        Env.add_user_binding name gen_scheme.body env)
    env
    program
;;
