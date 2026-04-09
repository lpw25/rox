(** Type declaration processing *)

(** Create type parameters as universal variables directly, returning
    a tvar_map for looking up type variable names and a list of univars. *)
let make_type_params decl =
  let tvar_env = ref Infer_type_expr.Ty_var_env.empty in
  let tys = ref [] in
  let univars =
    List.map
      (fun name ->
        let uv = Types.fresh_univar () in
        let ty = Types.Univar uv in
        tvar_env := Infer_type_expr.Ty_var_env.add name ty !tvar_env;
        tys := ty :: !tys;
        uv)
      decl.Ast.type_params
  in
  !tvar_env, List.rev !tys, univars
;;

let process_variant_decl env decl constructors =
  (* Create type parameters as universal variables *)
  let tvar_env, param_tys, univars = make_type_params decl in
  (* Register the type first for recursive references *)
  let type_info, inner_env =
    Env.add_type
      { type_ident = decl.Ast.type_name; type_params = univars; type_kind = Abstract }
      env
  in
  let type_ident = type_info.type_ident in
  (* The result type *)
  let result_ty = Types.constr type_ident param_tys in
  (* Process constructor argument types (using inner_env which has the
     type registered) *)
  let con_raw =
    List.map
      (fun (cdecl : Ast.constructor_decl) ->
        let con_arg =
          Option.map (Infer_type_expr.infer_type_expr inner_env tvar_env) cdecl.con_arg
        in
        cdecl.con_name, con_arg)
      constructors
  in
  (* Build each constructor's info and add to the environment
     (starting from inner_env which has the type registered) *)
  let con_infos, env =
    List.fold_left
      (fun (acc, env) (con_name, con_arg) ->
        let resolved, env =
          Env.add_constructor
            { con_ident = con_name; con_arg; con_result = result_ty }
            env
        in
        resolved :: acc, env)
      ([], inner_env)
      con_raw
  in
  let con_infos = List.rev con_infos in
  (* Update the type with Variant kind in the environment *)
  let env = Env.set_type_kind type_ident univars (Variant con_infos) env in
  (* Add constructors to user_bindings *)
  let env =
    List.fold_left
      (fun env (ci : Ident.constructor_ident Env.constructor_info) ->
        let ty =
          match ci.con_arg with
          | None -> ci.con_result
          | Some arg -> Types.Arrow (arg, ci.con_result)
        in
        let scheme = Types.poly univars ty in
        Env.add_user_binding (Ident.name ci.con_ident) scheme env)
      env
      con_infos
  in
  (* CR: Rather than have to build a scheme for the constructor
     here it would be better if the user bindings supported multiple
     forms of binding, and had a specific form of entry for
     constructors. *)
  env
;;

let process_alias_decl env decl body_te =
  let tvar_env, _, univars = make_type_params decl in
  (* Convert the alias body type expression to an internal type *)
  let body_ty = Infer_type_expr.infer_type_expr env tvar_env body_te in
  (* Add the type directly with the alias body *)
  let _, env =
    Env.add_type
      { type_ident = decl.type_name; type_params = univars; type_kind = Alias body_ty }
      env
  in
  env
;;

let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  match decl.type_kind with
  | Variant constructors -> process_variant_decl env decl constructors
  | Alias body_te -> process_alias_decl env decl body_te
;;
