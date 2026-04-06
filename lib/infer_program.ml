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
        let { Ast.val_rec; val_pat; val_params; val_body } = vd.value in
        if val_rec
        then (
          let name =
            match val_pat.value with
            | Ast.Var name -> name
            | _ ->
              Infer_error.type_error val_pat.loc "Recursive binding must be a variable"
          in
          let tv = Env.fresh_var env in
          let rec_info, env' =
            Env.add_value { value_ident = name; value_scheme = Types.mono tv } env
          in
          let inner_env = Env.enter_level env' in
          let expr_ty = Infer_expr.infer_fun inner_env val_params val_body in
          Infer_expr.unify_expr inner_env val_body.loc tv expr_ty;
          let gen_scheme =
            if val_params <> [] || Infer_expr.is_value val_body.value
            then Unify.generalize env tv
            else Types.mono tv
          in
          (* CR: Recursive definitions should always be values. In fact,
             they should always be lambdas. Please add tests that
             demonstrate this and give an error here if a recursive
             binding is not a function. *)
          let env =
            Env.set_value
              { value_ident = rec_info.value_ident; value_scheme = gen_scheme }
              env
          in
          Env.add_user_binding name gen_scheme.body env)
        else (
          let inner_env = Env.enter_level env in
          let expr_ty = Infer_expr.infer_fun inner_env val_params val_body in
          let can_generalize = val_params <> [] || Infer_expr.is_value val_body.value in
          let pat_ty, bindings = Infer_pattern.infer_pattern inner_env val_pat in
          Infer_expr.unify_expr inner_env val_pat.loc pat_ty expr_ty;
          let env =
            List.fold_left
              (fun env (info : string Env.value_info) ->
                let ty = info.value_scheme.body in
                let binding_scheme =
                  if can_generalize then Unify.generalize env ty else Types.mono ty
                in
                let _resolved, env =
                  Env.add_value
                    { value_ident = info.value_ident; value_scheme = binding_scheme }
                    env
                in
                Env.add_user_binding info.value_ident binding_scheme.body env)
              env
              bindings
          in
          (* For wildcard/non-binding patterns, still record the type *)
          if bindings = [] then Env.add_user_binding "_" expr_ty env else env))
    env
    program
;;
