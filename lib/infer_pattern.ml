(** Pattern type inference *)

(** Infer the type of a pattern, returning the type and new bindings *)
let rec infer_pattern env (pat : Ast.pattern Ast.located)
  : Types.ty * string Env.value_info list
  =
  let loc = pat.loc in
  match pat.value with
  | Var name ->
    let ty = Env.fresh_var env in
    let scheme = { Types.quantified = []; body = ty } in
    ty, [ { Env.value_ident = name; value_scheme = scheme } ]
  | Any ->
    let ty = Env.fresh_var env in
    ty, []
  | Lit (Int _) ->
    let int_ty = lookup_type_by_name env "int" in
    int_ty, []
  | Lit (Bool _) ->
    let bool_ty = lookup_type_by_name env "bool" in
    bool_ty, []
  | Lit Unit ->
    let unit_ty = lookup_type_by_name env "unit" in
    unit_ty, []
  | Con (name, arg_pat) ->
    (match Env.lookup_constructor name env with
     | None ->
       Infer_error.type_error loc (Printf.sprintf "Undefined constructor: %s" name)
     | Some con_info ->
       let fresh_arg, fresh_result = instantiate_constructor env con_info in
       (match fresh_arg, arg_pat with
        | None, None -> fresh_result, []
        | Some fa, Some arg_p ->
          let arg_ty, bindings = infer_pattern env arg_p in
          unify_pat env loc arg_ty fa;
          fresh_result, bindings
        | None, Some _ ->
          Infer_error.type_error
            loc
            (Printf.sprintf "Constructor %s does not take an argument" name)
        | Some _, None ->
          Infer_error.type_error
            loc
            (Printf.sprintf "Constructor %s requires an argument" name)))
  | Tuple pats ->
    let tys_and_bindings = List.map (infer_pattern env) pats in
    let tys = List.map fst tys_and_bindings in
    let bindings = List.concat_map snd tys_and_bindings in
    Types.Tuple tys, bindings
  | Constraint (p, te) ->
    let pat_ty, bindings = infer_pattern env p in
    let tvar_map = Infer_type_expr.collect_tvars_from_type_expr env te in
    let expected = Infer_type_expr.type_expr_to_ty env tvar_map te in
    unify_pat env loc pat_ty expected;
    pat_ty, bindings

(** Instantiate a constructor, returning (fresh_arg option, fresh_result) with shared variables *)
and instantiate_constructor env (con_info : Ident.constructor_ident Env.constructor_info) =
  let instantiated = Unify.instantiate env con_info.con_scheme in
  if con_info.con_has_arg
  then (
    match Types.repr instantiated with
    | Types.Arrow (fresh_arg, fresh_result) -> Some fresh_arg, fresh_result
    | _ -> assert false)
  else None, instantiated

and unify_pat env loc t1 t2 =
  try Unify.unify env t1 t2 with
  | Unify.Unification_error (_ty1, _ty2, msg) ->
    Infer_error.type_error loc (Printf.sprintf "%s" msg)

(** Lookup a built-in type by name *)
and lookup_type_by_name env name =
  match Env.lookup_type name env with
  | Some info -> Types.constr info.type_ident []
  | None ->
    Infer_error.type_error
      Ast.dummy_loc
      (Printf.sprintf "Built-in type %s not found" name)
;;
