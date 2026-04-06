(** Type declaration processing *)

(** Create type parameters as universal variables directly, returning
    a tvar_map for looking up type variable names and a list of univars. *)
let make_type_params decl =
  let params =
    List.map
      (fun name ->
        let uv = Types.fresh_univar () in
        name, Types.Univar uv, uv)
      decl.Ast.type_params
  in
  let tvar_map = List.map (fun (name, ty, _) -> name, ty) params in
  let univars = List.map (fun (_, _, uv) -> uv) params in
  tvar_map, univars
;;

let process_variant_decl env decl type_ident constructors =
  (* Register the type first for recursive references *)
  let type_info, inner_env =
    Env.add_type
      { type_ident = decl.type_name; type_params = []; type_kind = Abstract }
      env
    (* CR: Add a smart constructor for creating an abstract type. *)
    (* CR: These abstract types still need to have the right number of
       parameters. Add a test that demonstrates this by using no
       parameters in a recursive use of a type with parameters in its
       definition. *)
  in
  let tvar_map, univars = make_type_params decl in
  (* The result type *)
  let result_ty = Types.constr type_ident (List.map snd tvar_map) in
  (* Process constructor argument types (using inner_env which has the
     type registered) *)
  let con_raw =
    List.map
      (fun (cdecl : Ast.constructor_decl) ->
        let con_arg =
          Option.map (Infer_type_expr.infer_type_expr inner_env tvar_map) cdecl.con_arg
        in
        cdecl.con_name, con_arg)
      constructors
  in
  (* Now build each constructor's info and add to the original
     environment *)
  let con_infos, env =
    List.fold_left
      (fun (acc, env) (con_name, con_arg) ->
        let has_arg = Option.is_some con_arg in
        let scheme =
          match con_arg with
          | None -> { Types.quantified = univars; body = result_ty }
          | Some arg_ty ->
            let full_ty = Types.Arrow (arg_ty, result_ty) in
            { Types.quantified = univars; body = full_ty }
        in
        let resolved, env =
          Env.add_constructor
            { con_ident = con_name
            ; con_type_ident = type_ident
            ; con_scheme = scheme
            ; con_has_arg = has_arg
            }
            env
        in
        resolved :: acc, env)
      ([], env)
      con_raw
  in
  let con_infos = List.rev con_infos in
  (* Add the type with Variant kind to the environment *)
  let _, env =
    Env.add_type
      { type_ident = Ident.name type_ident
      ; type_params = []
      ; type_kind = Variant con_infos
      }
      env
  in
  (* Add constructors to user_bindings *)
  let env =
    List.fold_left
      (fun env (ci : Ident.constructor_ident Env.constructor_info) ->
        let ty = ci.con_scheme.body in
        Env.add_user_binding (Ident.name ci.con_ident) ty env)
      env
      con_infos
  in
  env
;;

let process_alias_decl env decl body_te =
  let tvar_map, univars = make_type_params decl in
  (* Convert the alias body type expression to an internal type *)
  let body_ty = Infer_type_expr.infer_type_expr env tvar_map body_te in
  let alias_scheme = { Types.quantified = univars; body = body_ty } in
  (* Add the type directly *)
  let _, env =
    Env.add_type
      { type_ident = decl.type_name; type_params = []; type_kind = Alias alias_scheme }
      env
  in
  (* CR: Aliases should have type parameters filled in correctly
     here. Make sure there are tests of aliases with parameters. *)
  env
;;

let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  match decl.type_kind with
  | Variant constructors ->
    process_variant_decl env inner_env decl type_info.type_ident constructors
  | Alias body_te ->
    (* Don't register first -- aliases cannot be recursive *)
    process_alias_decl env decl body_te
;;
