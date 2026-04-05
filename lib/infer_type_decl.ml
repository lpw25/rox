(** Type declaration processing *)

(** Desugar function parameters into nested Fun expressions *)
let desugar_fun_params params body =
  List.fold_right
    (fun pat acc -> { Ast.value = Ast.Fun (pat, acc); loc = pat.loc })
    params
    body
;;

(* CR: We should never type check things by desugaring them into another
   AST form. Instead the functions for type checking those forms should be
   sufficiently abstracted that they can be reused for the sugared form
   without having to manually desugar it. Please remove this function and
   make the code work without it. *)

(** Process a variant type declaration *)
let process_variant_decl env decl type_ident constructors =
  (* Enter a level above the type's scope for creating type parameters.
     These vars will be generalizable relative to env. *)
  let inner_env = Env.enter_level env in
  let tvar_map =
    List.map
      (fun name ->
        let tv = Env.fresh_var inner_env in
        name, tv)
      decl.Ast.type_params
  in
  let type_params =
    List.map
      (fun (_, tv) ->
        match tv with
        | Types.Var tvar -> tvar
        | _ -> assert false)
      tvar_map
  in
  (* The result type *)
  let result_ty = Types.constr type_ident (List.map snd tvar_map) in
  (* Process constructor argument types (using env which has the type registered) *)
  let con_raw =
    List.map
      (fun (cdecl : Ast.constructor_decl) ->
        let con_arg =
          Option.map (Infer_type_expr.type_expr_to_ty env tvar_map) cdecl.con_arg
        in
        cdecl.con_name, con_arg)
      constructors
  in
  (* Generalize the type parameters relative to env (before constructor additions).
     This replaces the inner-level type vars with universal variables. *)
  let result_scheme = Unify.generalize env result_ty in
  (* CR: We don't need to use generalization here. Instead we can just
     create the type parameters as universal variables from the
     start. *)
  let shared_univars = result_scheme.quantified in
  (* Now build each constructor's info and add to environment *)
  let con_infos, env =
    List.fold_left
      (fun (acc, env) (con_name, con_arg) ->
        let has_arg = Option.is_some con_arg in
        let scheme =
          match con_arg with
          | None -> { Types.quantified = shared_univars; body = result_ty }
          | Some arg_ty ->
            let full_ty = Types.Arrow (arg_ty, result_ty) in
            { Types.quantified = shared_univars; body = full_ty }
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
  (* CR: At the end, where we build the final environment here, we should be basing it off of the initial environment, rather than the
     inner one that contains a dummy binding for the type. *)
  (* Update the type definition with constructor info and type params *)
  let env = Env.set_type_kind type_ident type_params (Variant con_infos) env in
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

(** Process a type alias declaration *)
let process_alias_decl env decl type_ident body_te =
  (* Enter a level above the type's scope for creating type parameters. *)
  let inner_env = Env.enter_level env in
  let tvar_map =
    List.map
      (fun name ->
        let tv = Env.fresh_var inner_env in
        name, tv)
      decl.Ast.type_params
  in
  let type_params =
    List.map
      (fun (_, tv) ->
        match tv with
        | Types.Var tvar -> tvar
        | _ -> assert false)
      tvar_map
  in
  (* Convert the alias body type expression to an internal type *)
  let body_ty = Infer_type_expr.type_expr_to_ty env tvar_map body_te in
  (* Generalize the type parameters *)
  let alias_scheme = Unify.generalize env body_ty in
  (* CR: There is no need to use generalization here. Instead we can just
     create the parameters as universal variables from the beginning. *)
  (* Update the type definition to be an alias *)
  Env.set_type_kind type_ident type_params (Alias alias_scheme) env
;;

(* CR: This should be [add_type] because the type should not already
   be in the environment. *)

(** Process a type declaration, returning updated environment *)
let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  (* Register the type FIRST (this bumps the level for the type's scope) *)
  let type_info, env =
    Env.add_type
      { type_ident = decl.type_name; type_params = []; type_kind = Abstract }
      env
    (* CR: We should only add the type to the inner environment for the
       Variant case. Aliases should not be allowed to be recursive. Add
       a test to make sure recursive aliases are an error too. *)
  in
  let type_ident = type_info.type_ident in
  match decl.type_kind with
  | Variant constructors -> process_variant_decl env decl type_ident constructors
  | Alias body_te -> process_alias_decl env decl type_ident body_te
;;
