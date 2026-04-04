(* CR: This file needs an mli file. Never make an ml file without an mli file. *)
(* CR: This module should be renamed to [Infer_program]. *)

(** Type inference for the Rox language using Algorithm W *)

exception Type_error of Ast.location * string

(** Raise a type error at a given location *)
let type_error loc msg = raise (Type_error (loc, msg))

(* CR: This function should move into its own [Infer_type_expression] module. *)
(** Convert a source type expression to an internal type,
    using a mapping from type variable names to type variables *)
let rec type_expr_to_ty env tvar_map (te : Ast.type_expr) =
  match te with
  | Var name ->
    (match List.assoc_opt name tvar_map with
     | Some tv -> tv
     | None -> failwith (Printf.sprintf "Unbound type variable %s" name)
     (* CR: This should give a proper error, and an example of it should
        be in the test suite. *))
  | Con name ->
    (match Type_env.Name_lookup.find_type name env with
     | Some (id, _info) -> Types.Con id
     | None -> failwith (Printf.sprintf "Unbound type %s" name)
     (* CR: This should give a proper error, and an example of it should
        be in the test suite. *))
  | Arrow (t1, t2) ->
    Types.Arrow (type_expr_to_ty env tvar_map t1, type_expr_to_ty env tvar_map t2)
  | Tuple ts ->
    Types.Tuple (List.map (type_expr_to_ty env tvar_map) ts)
  | App (args, name) ->
    (match Type_env.Name_lookup.find_type name env with
     | Some (id, _info) ->
       Types.App (List.map (type_expr_to_ty env tvar_map) args, id)
     | None -> failwith (Printf.sprintf "Unbound type %s" name))
;;

(** Check if an expression is a syntactic value (for value restriction) *)
let rec is_value (e : Ast.expr) =
  match e with
  | Var _ | Lit _ | Fun _ -> true
  | Con (_, None) -> true
  | Con (_, Some arg) -> is_value arg.value
  | Tuple es -> List.for_all (fun e -> is_value e.Ast.value) es
  | _ -> false
;;

(** Lookup the type of a binary operator *)
let binop_name (op : Ast.binop) = Ast.string_of_binop op

(* CR: This function should move into its own [Infer_pattern] module. *)
(** Infer the type of a pattern, returning the type and new bindings *)
let rec infer_pattern env (pat : Ast.pattern Ast.located) : Types.ty * (string * Ident.value_ident * Types.scheme) list =
  let loc = pat.loc in
  match pat.value with
  | Var name ->
    let ty = Types.fresh_var () in
    let ident = Ident.create_value name in
    let scheme = { Types.quantified = []; body = ty } in
    (ty, [ name, ident, scheme ])
  | Wild ->
    let ty = Types.fresh_var () in
    (ty, [])
  | Lit (Int _) ->
    let int_ty = lookup_type_by_name env "int" in
    (int_ty, [])
  | Lit (Bool _) ->
    let bool_ty = lookup_type_by_name env "bool" in
    (bool_ty, [])
  | Lit Unit ->
    let unit_ty = lookup_type_by_name env "unit" in
    (unit_ty, [])
  | Con (name, arg_pat) ->
    (match Type_env.Name_lookup.find_constructor name env with
     | None -> type_error loc (Printf.sprintf "Undefined constructor: %s" name)
     | Some (_con_ident, con_info) ->
       (* Instantiate arg and result together to share type variables *)
       let (fresh_arg, fresh_result) = instantiate_constructor con_info in
       (match fresh_arg, arg_pat with
        | None, None ->
          (fresh_result, [])
        | Some fa, Some arg_p ->
          let (arg_ty, bindings) = infer_pattern env arg_p in
          unify_pat loc arg_ty fa;
          (fresh_result, bindings)
        | None, Some _ ->
          type_error loc (Printf.sprintf "Constructor %s does not take an argument" name)
        | Some _, None ->
          type_error loc (Printf.sprintf "Constructor %s requires an argument" name)))
  | Tuple pats ->
    let tys_and_bindings = List.map (infer_pattern env) pats in
    let tys = List.map fst tys_and_bindings in
    let bindings = List.concat_map snd tys_and_bindings in
    (Types.Tuple tys, bindings)

(** Instantiate a constructor, returning (fresh_arg option, fresh_result) with shared variables *)
and instantiate_constructor (con_info : Type_env.constructor_info) =
  match con_info.con_arg with
  | None ->
    let scheme = Types.generalize (-1) con_info.con_result in
    let result = Types.instantiate scheme in
    (None, result)
  | Some arg_ty ->
    (* Pack arg and result into a single type, generalize, instantiate together *)
    let full_ty = Types.Arrow (arg_ty, con_info.con_result) in
    let scheme = Types.generalize (-1) full_ty in
    let instantiated = Types.instantiate scheme in
    (match Types.repr instantiated with
     | Types.Arrow (fresh_arg, fresh_result) -> (Some fresh_arg, fresh_result)
     | _ -> failwith "unreachable" (* CR: use [assert false] to indicate code is unreachable *))

and generalize_constructor_full (con_info : Type_env.constructor_info) =
  match con_info.con_arg with
  | None -> Types.generalize (-1) con_info.con_result
  | Some arg_ty ->
    let full_ty = Types.Arrow (arg_ty, con_info.con_result) in
    Types.generalize (-1) full_ty

and unify_pat loc t1 t2 =
  try Unify.unify t1 t2 with
  | Unify.Unification_error (_ty1, _ty2, msg) ->
    type_error loc (Printf.sprintf "%s" msg)

(** Lookup a built-in type by name *)
and lookup_type_by_name env name =
  match Type_env.Name_lookup.find_type name env with
  | Some (id, _) -> Types.Con id
  | None -> failwith (Printf.sprintf "Built-in type %s not found" name)
     (* CR: This should give a proper error, and an example of it should
        be in the test suite. *)
;;

(* CR: This function should move into its own [Infer_expression] module. *)
(** Infer the type of an expression *)
let rec infer_expr env (expr : Ast.expr Ast.located) : Types.ty =
  let loc = expr.loc in
  match expr.value with
  | Var name ->
    (match Type_env.Name_lookup.find_value name env with
     | Some (_ident, scheme) -> Types.instantiate scheme
     | None -> type_error loc (Printf.sprintf "Undefined variable: %s" name))
  | Lit (Int _) -> lookup_type_by_name env "int"
  | Lit (Bool _) -> lookup_type_by_name env "bool"
  | Lit Unit -> lookup_type_by_name env "unit"
  | Fun (pat, body) ->
    let (pat_ty, bindings) = infer_pattern env pat in
    let env' = List.fold_left
      (fun env (_name, ident, scheme) -> Type_env.extend_value ident scheme env)
      env bindings
    in
    let body_ty = infer_expr env' body in
    Types.Arrow (pat_ty, body_ty)
  | App (func, arg) ->
    let func_ty = infer_expr env func in
    let arg_ty = infer_expr env arg in
    let result_ty = Types.fresh_var () in
    (try Unify.unify func_ty (Types.Arrow (arg_ty, result_ty)) with
     | Unify.Unification_error (_ty1, _ty2, msg) ->
       if String.length msg > 0 && msg.[0] = 'O' (* Occurs check *)
       then type_error loc msg
       else
         let func_ty_repr = Types.repr func_ty in
         (match func_ty_repr with
          | Types.Arrow _ ->
            type_error loc (Printf.sprintf "Type mismatch: %s" msg)
          | _ ->
            type_error loc (Printf.sprintf "Cannot apply non-function type %s" (Types.string_of_ty func_ty))));
    result_ty
  | Let (pat, e1, e2) ->
    Types.enter_level ();
    let e1_ty = infer_expr env e1 in
    Types.exit_level ();
    let can_generalize = is_value e1.Ast.value in
    let env' =
      match pat.Ast.value with
      | Ast.Var name ->
        let scheme =
          if can_generalize
          then Types.generalize (Types.get_current_level ()) e1_ty
          else { Types.quantified = []; body = e1_ty }
        in
        let ident = Ident.create_value name in
        Type_env.extend_value ident scheme env
      | _ ->
        let (pat_ty, bindings) = infer_pattern env pat in
        unify_expr loc pat_ty e1_ty;
        List.fold_left
          (fun env (name, ident, _scheme) ->
            let ty = lookup_binding_ty name bindings e1_ty in
            let binding_scheme =
              if can_generalize
              then Types.generalize (Types.get_current_level ()) ty
              else { Types.quantified = []; body = ty }
            in
            Type_env.extend_value ident binding_scheme env)
          env bindings
    in
    infer_expr env' e2
  | Let_rec (name, e1, e2) ->
    let tv = Types.fresh_var () in
    let ident = Ident.create_value name in
    let env' = Type_env.extend_value ident { Types.quantified = []; body = tv } env in
    Types.enter_level ();
    let e1_ty = infer_expr env' e1 in
    Types.exit_level ();
    unify_expr loc tv e1_ty;
    let gen_scheme =
      if is_value e1.value
      then Types.generalize (Types.get_current_level ()) tv
      else { Types.quantified = []; body = tv }
    in
    let env'' = Type_env.extend_value ident gen_scheme env in
    infer_expr env'' e2
  | Tuple es ->
    let tys = List.map (infer_expr env) es in
    Types.Tuple tys
  | Con (name, arg) ->
    (match Type_env.Name_lookup.find_constructor name env with
     | None -> type_error loc (Printf.sprintf "Undefined constructor: %s" name)
     | Some (_con_ident, con_info) ->
       let (fresh_arg, fresh_result) = instantiate_constructor con_info in
       (match fresh_arg, arg with
        | None, None -> fresh_result
        | Some fa, Some arg_expr ->
          let arg_ty = infer_expr env arg_expr in
          unify_expr loc fa arg_ty;
          fresh_result
        | None, Some _ ->
          type_error loc (Printf.sprintf "Constructor %s does not take an argument" name)
        | Some _, None ->
          (* Return as a function type *)
          let scheme = generalize_constructor_full con_info in
          Types.instantiate scheme))
  | If (cond, then_e, else_e) ->
    let cond_ty = infer_expr env cond in
    let bool_ty = lookup_type_by_name env "bool" in
    unify_expr cond.loc cond_ty bool_ty;
    let then_ty = infer_expr env then_e in
    let else_ty = infer_expr env else_e in
    (try Unify.unify then_ty else_ty with
     | Unify.Unification_error (_ty1, _ty2, _msg) ->
       type_error loc (Printf.sprintf "If branches have different types: %s and %s"
         (Types.string_of_ty then_ty) (Types.string_of_ty else_ty)));
    then_ty
  | Match (scrutinee, cases) ->
    let scrut_ty = infer_expr env scrutinee in
    let result_ty = Types.fresh_var () in
    List.iter (fun (pat, body) ->
      let (pat_ty, bindings) = infer_pattern env pat in
      (try Unify.unify scrut_ty pat_ty with
       | Unify.Unification_error (_ty1, _ty2, _msg) ->
         type_error pat.loc (Printf.sprintf "Pattern type %s doesn't match scrutinee type %s"
           (Types.string_of_ty pat_ty) (Types.string_of_ty scrut_ty)));
      let env' = List.fold_left
        (fun env (_name, ident, scheme) -> Type_env.extend_value ident scheme env)
        env bindings
      in
      let body_ty = infer_expr env' body in
      unify_expr body.loc result_ty body_ty
    ) cases;
    result_ty
  | Binop (op, e1, e2) ->
    let op_name = binop_name op in
    (match Type_env.Name_lookup.find_value op_name env with
     | None -> type_error loc (Printf.sprintf "Undefined operator: %s" op_name)
     | Some (_ident, scheme) ->
       let op_ty = Types.instantiate scheme in
       let e1_ty = infer_expr env e1 in
       let e2_ty = infer_expr env e2 in
       let result_ty = Types.fresh_var () in
       let intermediate_ty = Types.fresh_var () in
       unify_expr loc op_ty (Types.Arrow (e1_ty, intermediate_ty));
       unify_expr loc intermediate_ty (Types.Arrow (e2_ty, result_ty));
       result_ty)

and unify_expr loc t1 t2 =
  try Unify.unify t1 t2 with
  | Unify.Unification_error (ty1, ty2, msg) ->
    type_error loc (Printf.sprintf "%s: Cannot unify %s with %s"
      msg (Types.string_of_ty ty1) (Types.string_of_ty ty2))

and lookup_binding_ty name bindings default_ty =
  match List.find_opt (fun (n, _, _) -> n = name) bindings with
  | Some (_, _, scheme) -> scheme.body
  | None -> default_ty
;;

(* CR: This function should move into its own [Infer_type_decl] module. *)
(** Process a type declaration, returning updated environment *)
let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  let type_ident = Ident.create_type decl.type_name in
  (* Create type variables for parameters *)
  let tvar_map = List.map (fun name ->
    let tv = Types.fresh_var () in
    (name, tv)
  ) decl.type_params in
  let type_params = List.map (fun (_, tv) ->
    match tv with
    | Types.Var tvar -> tvar
    | _ -> failwith "unreachable" (* CR: use [assert false] to indicate code is unreachable *)
  ) tvar_map in
  (* The result type *)
  let result_ty =
    match type_params with
    | [] -> Types.Con type_ident
    | _ -> Types.App (List.map snd tvar_map, type_ident)
  in
  (* Register the type FIRST so constructors can reference it recursively *)
  let env = Type_env.extend_type type_ident type_params Abstract env in
  (* Process constructors *)
  let con_infos = List.map (fun (cdecl : Ast.constructor_decl) ->
    let con_ident = Ident.create_constructor cdecl.con_name in
    let con_arg = Option.map (type_expr_to_ty env tvar_map) cdecl.con_arg in
    { Type_env.con_ident
    ; con_type_ident = type_ident
    ; con_arg
    ; con_result = result_ty
    }
  ) decl.constructors in
  (* Update the type definition with constructor info *)
  let env = Type_env.extend_type type_ident type_params (Variant con_infos) env in
  let env = List.fold_left (fun env (ci : Type_env.constructor_info) ->
    Type_env.extend_constructor ci.con_ident type_ident ci.con_arg ci.con_result env
  ) env con_infos in
  (* Add constructors to user_bindings *)
  let env = List.fold_left (fun env (ci : Type_env.constructor_info) ->
    let scheme = generalize_constructor_full ci in
    let ty = scheme.body in
    Type_env.add_user_binding (Ident.name ci.con_ident) ty env
  ) env con_infos in
  env
;;

(** Desugar function parameters into nested Fun expressions *)
let desugar_fun_params params body =
  List.fold_right (fun pat acc ->
    { Ast.value = Ast.Fun (pat, acc); loc = pat.loc }
  ) params body
;;

(** Infer types for a program (list of declarations) *)
let infer_program (program : Ast.program) : Type_env.t =
  (* Reset type variable counter for consistent output *)
  Types.reset_type_var_counter ();
  Types.reset_level ();
  Ident.reset_counters ();
  let env = Type_env.initial_env in
  List.fold_left (fun env decl ->
    match decl with
    | Ast.Type td ->
      process_type_decl env td
    | Ast.Val (pat, expr) ->
      Types.enter_level ();
      let expr_ty = infer_expr env expr in
      Types.exit_level ();
      let can_generalize = is_value expr.Ast.value in
      (match pat.Ast.value with
       | Ast.Var name ->
         (* Simple variable binding - bind the generalized scheme directly *)
         let scheme =
           if can_generalize
           then Types.generalize (Types.get_current_level ()) expr_ty
           else { Types.quantified = []; body = expr_ty }
         in
         let ident = Ident.create_value name in
         let env = Type_env.extend_value ident scheme env in
         Type_env.add_user_binding name scheme.body env
       | Ast.Wild ->
         (* Wildcard - just type-check and record the type *)
         Type_env.add_user_binding "_" expr_ty env
       | _ ->
         (* Complex pattern - destructure *)
         let (pat_ty, bindings) = infer_pattern env pat in
         unify_expr expr.loc pat_ty expr_ty;
         List.fold_left
           (fun env (name, ident, _scheme) ->
             let ty = lookup_binding_ty name bindings expr_ty in
             let binding_scheme =
               if can_generalize
               then Types.generalize (Types.get_current_level ()) ty
               else { Types.quantified = []; body = ty }
             in
             let env = Type_env.extend_value ident binding_scheme env in
             Type_env.add_user_binding name binding_scheme.body env)
           env bindings)
    | Ast.Val_fun (name, params, body) ->
      let desugared = desugar_fun_params params body in
      Types.enter_level ();
      let expr_ty = infer_expr env desugared in
      Types.exit_level ();
      let ident = Ident.create_value name in
      let gen_scheme = Types.generalize (Types.get_current_level ()) expr_ty in
      let env = Type_env.extend_value ident gen_scheme env in
      let env = Type_env.add_user_binding name gen_scheme.body env in
      env
    | Ast.Val_rec (name, params, body) ->
      let tv = Types.fresh_var () in
      let ident = Ident.create_value name in
      let env' = Type_env.extend_value ident { Types.quantified = []; body = tv } env in
      let desugared = desugar_fun_params params body in
      Types.enter_level ();
      let expr_ty = infer_expr env' desugared in
      Types.exit_level ();
      unify_expr body.loc tv expr_ty;
      let gen_scheme =
        if params <> [] || is_value desugared.value
        then Types.generalize (Types.get_current_level ()) tv
        else { Types.quantified = []; body = tv }
      in
      let env = Type_env.extend_value ident gen_scheme env in
      let env = Type_env.add_user_binding name gen_scheme.body env in
      env
  ) env program
;;
