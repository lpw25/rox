(** Type declaration processing *)

(** Create type parameters as universal variables directly, returning
    a tvar_map for looking up type variable names, the param types in
    declaration order, the univars themselves, and the declared
    variance annotations (or [None] when no annotation was given). *)
let make_type_params (decl : Ast.type_decl) =
  let tvar_env = ref Infer_type_expr.Ty_var_env.empty in
  let tys = ref [] in
  let params =
    List.map
      (fun (tp : Ast.type_param) ->
        let uv = Types.fresh_univar () in
        let ty = Types.Univar uv in
        tvar_env := Infer_type_expr.Ty_var_env.add tp.name ty !tvar_env;
        tys := ty :: !tys;
        uv, Variance.of_ast_option tp.variance)
      decl.params
  in
  let univars = List.map fst params in
  let declared = List.map snd params in
  !tvar_env, List.rev !tys, univars, declared
;;

(** Compute the variance contribution of [target] inside [ty], assuming
    that the surrounding context places [target] at variance [outer].
    Refinements are transparent (their formula content does not feed
    into variance), matching how every other type operation treats
    them. *)
let rec variance_in env outer (target : Types.univar) ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Univar uv when uv.uid = target.uid -> outer
  | Types.Univar _ -> Variance.Bivariant
  | Types.Var _ -> Variance.Bivariant [@coverage off]
  | Types.Constr c ->
    let info = Env.find_type c.id env in
    List.fold_left2
      (fun acc (_uv, param_var) arg_ty ->
        let inner = variance_in env (Variance.compose outer param_var) target arg_ty in
        Variance.join acc inner)
      Variance.Bivariant
      info.params
      c.args
  | Types.Arrow (t1, t2) ->
    let v1 = variance_in env (Variance.compose outer Variance.Contravariant) target t1 in
    let v2 = variance_in env outer target t2 in
    Variance.join v1 v2
  | Types.Tuple tys ->
    List.fold_left
      (fun acc ty -> Variance.join acc (variance_in env outer target ty))
      Variance.Bivariant
      tys
  | Types.Refine (_, inner, _) -> variance_in env outer target inner
;;

(** Compute the variance of each parameter across a list of body types
    (e.g. all the constructor argument types of a variant declaration,
    or just the alias body). The starting [outer] is
    [Strictly_covariant] because constructor fields and alias bodies
    are strictly positive positions; [compose] downgrades to plain
    [Covariant] as soon as an occurrence passes under a double negation
    or a non-strictly-covariant constructor parameter.

    A single pass suffices even for recursive declarations, with the
    type's own parameters held at their initial [Bivariant] in [env]:
    recursion is regular and strictly positive (checked by
    [check_recursive_occurrences] before this runs), so a recursive
    occurrence applies the type to its bare parameters at composed
    variance [Strictly_covariant] or [Bivariant]. Its contribution to
    parameter [i]'s variance [v_i] is therefore
    [compose (Strictly_covariant, v_i) = v_i] — absorbed by the join —
    or [Bivariant], the join's identity; either way the least fixed
    point is just the join of the non-recursive occurrences. *)
let variances_in_bodies env params bodies =
  List.map
    (fun param ->
      List.fold_left
        (fun acc body ->
          Variance.join acc (variance_in env Variance.Strictly_covariant param body))
        Variance.Bivariant
        bodies)
    params
;;

(** Check one recursive occurrence of the type being defined, applied
    to [args]. The occurrence must sit at a strictly positive —
    strictly covariant or bivariant — position. Everything else is
    rejected: contravariant and invariant occurrences (as in
    [type t = C of (t -> int)]), but also merely covariant ones —
    under a double negation, or inside a covariant-but-not-strictly-
    covariant constructor parameter. Non-strictly-positive recursion
    lets non-recursive functions diverge, which the refinement logic's
    encoding of user-defined functions cannot admit.

    The recursion must also be regular: [args] must be exactly the
    declared parameters [params], in order. *)
let check_recursive_occurrence ~loc ~name params outer args =
  (match outer with
   | Variance.Strictly_covariant | Variance.Bivariant -> ()
   | Variance.Covariant | Variance.Contravariant | Variance.Invariant ->
     let position =
       match outer with
       | Variance.Covariant -> "a non-strictly-positive"
       | Variance.Contravariant -> "a contravariant"
       | Variance.Invariant -> "an invariant"
       | Variance.Strictly_covariant | Variance.Bivariant -> assert false [@coverage off]
     in
     raise
       (Infer_error.type_error
          loc
          (Printf.sprintf "Type %s is used recursively in %s position" name position)));
  let regular =
    List.for_all2
      (fun (param : Types.univar) arg ->
        match Types.repr arg with
        | Types.Univar uv -> uv.uid = param.uid
        | _ -> false)
      params
      args
  in
  if not regular
  then
    raise
      (Infer_error.type_error
         loc
         (Printf.sprintf "Type %s is used recursively with different parameters" name))
;;

(** Walk a declaration body and check every recursive occurrence of the
    type being defined (see [check_recursive_occurrence]). [outer] is
    the variance of the position reached so far, starting from
    [Strictly_covariant] at the root of a constructor field. The walk
    composes through the parameters of every constructor it passes
    under; only previously-declared types' variances matter, since a
    regular recursive occurrence applies the defined type to bare
    parameters, so this can run before the defined type's own variances
    are inferred. *)
let rec check_recursive_occurrences env ~loc ~name type_ident params outer ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Univar _ -> ()
  | Types.Var _ -> () [@coverage off]
  | Types.Constr c ->
    if Ident.equal c.id type_ident
    then check_recursive_occurrence ~loc ~name params outer c.args;
    let info = Env.find_type c.id env in
    List.iter2
      (fun (_, param_var) arg ->
        check_recursive_occurrences
          env
          ~loc
          ~name
          type_ident
          params
          (Variance.compose outer param_var)
          arg)
      info.params
      c.args
  | Types.Arrow (t1, t2) ->
    check_recursive_occurrences
      env
      ~loc
      ~name
      type_ident
      params
      (Variance.compose outer Variance.Contravariant)
      t1;
    check_recursive_occurrences env ~loc ~name type_ident params outer t2
  | Types.Tuple tys ->
    List.iter (check_recursive_occurrences env ~loc ~name type_ident params outer) tys
  | Types.Refine (_, inner, _) ->
    check_recursive_occurrences env ~loc ~name type_ident params outer inner
;;

(** Check that declared variance annotations are consistent with the
    inferred variances. Each declared annotation must allow the
    inferred variance; otherwise the declaration is rejected. *)
let check_declared_variances ~loc ~name declared inferred =
  List.iter2
    (fun decl inf ->
      match decl with
      | None -> ()
      | Some d ->
        if not (Variance.allows_declared ~declared:d ~inferred:inf)
        then
          raise
            (Infer_error.type_error
               loc
               (Printf.sprintf
                  "Type %s declares a parameter %s but it is used %s"
                  name
                  (Variance.to_string d)
                  (Variance.to_string inf))))
    declared
    inferred
;;

(** For a variant declaration, the user may deliberately tighten the
    exported variance below what the body permits (e.g. declaring a
    parameter [+'a] when the body would also allow bivariance, to
    expose only the covariant interface). The declared annotation
    overrides the inferred one when present. *)
let reconcile_variant_variances ~loc ~name declared inferred =
  check_declared_variances ~loc ~name declared inferred;
  List.map2
    (fun decl inf ->
      match decl with
      | None -> inf
      | Some d -> d)
    declared
    inferred
;;

(** For an alias the variance is fully determined by the body — there
    is nothing to abstract over — so the declared annotation is only
    checked, never used to override the inferred result. *)
let reconcile_alias_variances ~loc ~name declared inferred =
  check_declared_variances ~loc ~name declared inferred;
  inferred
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

let process_variant_decl env loc (decl : Ast.type_decl) constructors =
  let tvar_env, param_tys, univars, declared = make_type_params decl in
  let initial_params = List.map (fun uv -> uv, Variance.Bivariant) univars in
  let type_info, inner_env =
    Env.add_type { ident = decl.name; params = initial_params; kind = Abstract } env
  in
  let type_ident = type_info.ident in
  let result_ty = Types.constr type_ident param_tys in
  let con_raw =
    List.map
      (fun (cdecl : Ast.constructor_decl) ->
        let args = con_args_of_payload inner_env tvar_env cdecl.arg in
        cdecl.name, args)
      constructors
  in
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
  let env = Env.set_type_kind type_ident initial_params (Variant con_infos) env in
  let bodies = List.concat_map (fun (_, args) -> args) con_raw in
  List.iter
    (check_recursive_occurrences
       env
       ~loc
       ~name:decl.name
       type_ident
       univars
       Variance.Strictly_covariant)
    bodies;
  let inferred = variances_in_bodies env univars bodies in
  let final = reconcile_variant_variances ~loc ~name:decl.name declared inferred in
  let env = Env.set_type_variance type_ident final env in
  let final_params = List.combine univars final in
  let env = Env.add_user_type ~name:decl.name ~params:final_params env in
  List.fold_left (fun env ci -> Env.add_user_constructor ci univars env) env con_infos
;;

let process_alias_decl env loc (decl : Ast.type_decl) body_te =
  let tvar_env, _, univars, declared = make_type_params decl in
  let body_ty = Infer_type_expr.infer_type_expr env tvar_env body_te in
  let initial_params = List.map (fun uv -> uv, Variance.Bivariant) univars in
  let type_info, env =
    Env.add_type { ident = decl.name; params = initial_params; kind = Alias body_ty } env
  in
  let inferred = variances_in_bodies env univars [ body_ty ] in
  let final = reconcile_alias_variances ~loc ~name:decl.name declared inferred in
  let env = Env.set_type_variance type_info.ident final env in
  let final_params = List.combine univars final in
  Env.add_user_type ~name:decl.name ~params:final_params env
;;

let process_type_decl env (td : Ast.type_decl Ast.located) =
  let decl = td.value in
  match decl.kind with
  | Variant constructors -> process_variant_decl env td.loc decl constructors
  | Alias body_te -> process_alias_decl env td.loc decl body_te
;;
