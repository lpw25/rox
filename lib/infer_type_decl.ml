(** Type declaration processing *)

(** Desugar function parameters into nested Fun expressions *)
let desugar_fun_params params body =
  List.fold_right (fun pat acc ->
    { Ast.value = Ast.Fun (pat, acc); loc = pat.loc }
  ) params body
;;

(** Process a type declaration, returning updated environment *)
let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  (* Create type variables for parameters *)
  let tvar_map = List.map (fun name ->
    let tv = Types.fresh_var () in
    (name, tv)
  ) decl.type_params in
  let type_params = List.map (fun (_, tv) ->
    match tv with
    | Types.Var tvar -> tvar
    | _ -> assert false
  ) tvar_map in
  (* Register the type FIRST so constructors can reference it recursively *)
  let (type_info, env) =
    Type_env.add_type
      { type_ident = decl.type_name; type_params; type_kind = Abstract }
      env
  in
  let type_ident = type_info.type_ident in
  (* The result type *)
  let result_ty = Types.Constr (type_ident, List.map snd tvar_map) in
  (* Process constructor argument types (before generalizing the shared type vars) *)
  let con_raw = List.map (fun (cdecl : Ast.constructor_decl) ->
    let con_arg = Option.map (Infer_type_expr.type_expr_to_ty env tvar_map) cdecl.con_arg in
    (cdecl.con_name, con_arg)
  ) decl.constructors in
  (* Generalize the shared type parameters once by generalizing the result type.
     This sets bindings on the shared type variables to Univar nodes. *)
  let result_scheme = Unify.generalize (-1) result_ty in
  let shared_univars = result_scheme.quantified in
  (* Now build each constructor's info and add to environment *)
  let (con_infos, env) = List.fold_left (fun (acc, env) (con_name, con_arg) ->
    let has_arg = Option.is_some con_arg in
    let scheme =
      match con_arg with
      | None ->
        { Types.quantified = shared_univars; body = result_ty }
      | Some arg_ty ->
        let full_ty = Types.Arrow (arg_ty, result_ty) in
        { Types.quantified = shared_univars; body = full_ty }
    in
    let (resolved, env) =
      Type_env.add_constructor
        { con_ident = con_name
        ; con_type_ident = type_ident
        ; con_scheme = scheme
        ; con_has_arg = has_arg
        }
        env
    in
    (resolved :: acc, env)
  ) ([], env) con_raw in
  let con_infos = List.rev con_infos in
  (* Update the type definition with constructor info *)
  let env = Type_env.set_type_kind type_ident (Variant con_infos) env in
  (* Add constructors to user_bindings *)
  let env = List.fold_left (fun env (ci : Ident.constructor_ident Type_env.constructor_info) ->
    let ty = ci.con_scheme.body in
    Type_env.add_user_binding (Ident.name ci.con_ident) ty env
  ) env con_infos in
  env
;;
