(** Pattern type inference *)

(** Infer the type of a pattern, returning the type and new bindings *)
let rec infer_pattern env (pat : Ast.pattern Ast.located)
  : Types.ty * (string * Types.ty) list
  =
  let loc = pat.loc in
  match pat.value with
  | Var name ->
    let ty = Env.fresh_var env in
    ty, [ name, ty ]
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
  | Con (name, arg_pats) ->
    (match Env.lookup_constructor name env with
     | None ->
       raise
         (Infer_error.type_error loc (Printf.sprintf "Undefined constructor: %s" name))
     | Some con_info ->
       let fresh_args, fresh_result = Unify.instantiate_constructor env con_info in
       let expected = List.length fresh_args in
       let got = List.length arg_pats in
       if expected <> got
       then
         raise
           (Infer_error.type_error
              loc
              (Printf.sprintf
                 "Constructor %s expects %d argument%s but got %d"
                 name
                 expected
                 (if expected = 1 then "" else "s")
                 got));
       let bindings =
         List.fold_left2
           (fun acc arg_p fa ->
             let arg_ty, bindings = infer_pattern env arg_p in
             unify_pat env loc arg_ty fa;
             acc @ bindings)
           []
           arg_pats
           fresh_args
       in
       fresh_result, bindings)
  | Tuple pats ->
    let tys_and_bindings = List.map (infer_pattern env) pats in
    let tys = List.map fst tys_and_bindings in
    let bindings = List.concat_map snd tys_and_bindings in
    Types.Tuple tys, bindings
  | Constraint (p, te) ->
    let pat_ty, bindings = infer_pattern env p in
    let expected = Infer_type_expr.infer_type_scheme env te in
    unify_pat env loc pat_ty expected;
    pat_ty, bindings

and unify_pat env loc t1 t2 =
  try Unify.unify env t1 t2 with
  | Unify.Unification_error (_ty1, _ty2, msg) ->
    raise (Infer_error.type_error loc (Printf.sprintf "%s" msg))

(** Lookup a built-in type by name *)
and lookup_type_by_name env name =
  match Env.lookup_type name env with
  | Some info -> Types.constr info.ident []
  | None ->
    raise
      (Infer_error.type_error
         Ast.dummy_loc
         (Printf.sprintf "Built-in type %s not found" name)) [@coverage off]
;;
