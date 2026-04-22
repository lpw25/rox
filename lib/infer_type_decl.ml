(** Type declaration processing *)

(** Create type parameters as universal variables directly, returning
    a tvar_map for looking up type variable names and a list of univars.
    Variance annotations are parsed but not yet used — they will drive the
    variance-inference fixpoint added in a later phase. *)
let make_type_params (decl : Ast.type_decl) =
  let tvar_env = ref Infer_type_expr.Ty_var_env.empty in
  let tys = ref [] in
  let univars =
    List.map
      (fun (tp : Ast.type_param) ->
        let uv = Types.fresh_univar () in
        let ty = Types.Univar uv in
        tvar_env := Infer_type_expr.Ty_var_env.add tp.name ty !tvar_env;
        tys := ty :: !tys;
        uv)
      decl.params
  in
  !tvar_env, List.rev !tys, univars
;;

(** Convert a surface constructor payload to the list of internal argument
    types. Named components are rejected for now; they will be handled
    once the refinement machinery lands. *)
let con_args_of_payload env tvar_env (components : Ast.con_component list) =
  List.map
    (fun (c : Ast.con_component) ->
      match c.name with
      | None -> Infer_type_expr.infer_type_expr env tvar_env c.ty
      | Some _ ->
        raise
          (Infer_error.type_error
             Ast.dummy_loc
             "Dependent constructor payloads are not yet supported"))
    components
;;

let process_variant_decl env (decl : Ast.type_decl) constructors =
  (* Create type parameters as universal variables *)
  let tvar_env, param_tys, univars = make_type_params decl in
  (* Register the type first for recursive references *)
  let type_info, inner_env =
    Env.add_type { ident = decl.name; params = univars; kind = Abstract } env
  in
  let type_ident = type_info.ident in
  (* The result type *)
  let result_ty = Types.constr type_ident param_tys in
  (* Process constructor argument types (using inner_env which has the
     type registered) *)
  let con_raw =
    List.map
      (fun (cdecl : Ast.constructor_decl) ->
        let args = con_args_of_payload inner_env tvar_env cdecl.arg in
        cdecl.name, args)
      constructors
  in
  (* Build each constructor's info and add to the environment
     (starting from inner_env which has the type registered) *)
  let con_infos, env =
    List.fold_left
      (fun (acc, env) (con_name, args) ->
        let resolved, env =
          Env.add_constructor { ident = con_name; args; result = result_ty } env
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
    List.fold_left (fun env ci -> Env.add_user_constructor ci univars env) env con_infos
  in
  env
;;

let process_alias_decl env (decl : Ast.type_decl) body_te =
  let tvar_env, _, univars = make_type_params decl in
  (* Convert the alias body type expression to an internal type *)
  let body_ty = Infer_type_expr.infer_type_expr env tvar_env body_te in
  (* Add the type directly with the alias body *)
  let _, env =
    Env.add_type { ident = decl.name; params = univars; kind = Alias body_ty } env
  in
  env
;;

let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  match decl.kind with
  | Variant constructors -> process_variant_decl env decl constructors
  | Alias body_te -> process_alias_decl env decl body_te
;;
