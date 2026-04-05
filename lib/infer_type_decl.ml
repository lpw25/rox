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
  (* Register the type FIRST (this bumps the level for the type's scope) *)
  let (type_info, env) =
    Env.add_type
      { type_ident = decl.type_name; type_params = []; type_kind = Abstract }
      env
  in
  let type_ident = type_info.type_ident in
  (* Enter a level above the type's scope for creating type parameters.
     These vars will be generalizable relative to env. *)
  let inner_env = Env.enter_level env in
  let tvar_map = List.map (fun name ->
    let tv = Env.fresh_var inner_env in
    (name, tv)
  ) decl.type_params in
  let type_params = List.map (fun (_, tv) ->
    match tv with
    | Types.Var tvar -> tvar
    | _ -> assert false
  ) tvar_map in
  (* The result type *)
  let result_ty = Types.Constr (type_ident, List.map snd tvar_map) in
  (* Process constructor argument types (using env which has the type registered) *)
  let con_raw = List.map (fun (cdecl : Ast.constructor_decl) ->
    let con_arg = Option.map (Infer_type_expr.type_expr_to_ty env tvar_map) cdecl.con_arg in
    (cdecl.con_name, con_arg)
  ) decl.constructors in
  (* Generalize the type parameters relative to env (before constructor additions).
     This replaces the inner-level type vars with universal variables. *)
  let result_scheme = Unify.generalize env result_ty in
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
      Env.add_constructor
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
  (* Update the type definition with constructor info and type params *)
  let env = Env.set_type_kind type_ident type_params (Variant con_infos) env in
  (* Add constructors to user_bindings *)
  let env = List.fold_left (fun env (ci : Ident.constructor_ident Env.constructor_info) ->
    let ty = ci.con_scheme.body in
    Env.add_user_binding (Ident.name ci.con_ident) ty env
  ) env con_infos in
  env
;;
