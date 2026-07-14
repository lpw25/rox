(** Pattern type inference *)

(** Infer the type of a pattern, resolving its binders to fresh stamped
    idents. Returns the typed pattern and the environment extended with
    the pattern's bindings (as monomorphic schemes — generalisation, when
    it applies, is the caller's job). Lifting the result type to [env]'s
    level makes it well-formed at the pattern's entry environment; the
    binders' types are sub-terms of it, so they are lifted with it. *)
let rec infer_pattern env (pat : Ast.pattern Ast.located) : Typed_ast.pattern * Env.t =
  let loc = pat.loc in
  match pat.value with
  | Var name ->
    let ty = Env.fresh_var env in
    let info, env = Env.add_value { ident = name; scheme = Types.mono ty } env in
    { pat_desc = Var info.ident; pat_ty = ty; pat_loc = loc }, env
  | Any ->
    let ty = Env.fresh_var env in
    { pat_desc = Any; pat_ty = ty; pat_loc = loc }, env
  | Lit (Int _ as l) ->
    { pat_desc = Lit l; pat_ty = Types.constr Env.int_ident []; pat_loc = loc }, env
  | Lit (Bool _ as l) ->
    { pat_desc = Lit l; pat_ty = Types.constr Env.bool_ident []; pat_loc = loc }, env
  | Lit (Unit as l) ->
    { pat_desc = Lit l; pat_ty = Types.constr Env.unit_ident []; pat_loc = loc }, env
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
       let args_rev, env =
         List.fold_left2
           (fun (acc, env) arg_pat fa ->
             let arg_t, env = infer_pattern env arg_pat in
             unify_pat env loc arg_t.Typed_ast.pat_ty fa;
             arg_t :: acc, env)
           ([], env)
           arg_pats
           fresh_args
       in
       ( { pat_desc = Con (con_info.ident, List.rev args_rev)
         ; pat_ty = fresh_result
         ; pat_loc = loc
         }
       , env ))
  | Tuple pats ->
    let pats_rev, env =
      List.fold_left
        (fun (acc, env) p ->
          let pat_t, env = infer_pattern env p in
          pat_t :: acc, env)
        ([], env)
        pats
    in
    let pats_t = List.rev pats_rev in
    let tys = List.map (fun (p : Typed_ast.pattern) -> Unify.lift env p.pat_ty) pats_t in
    { pat_desc = Tuple pats_t; pat_ty = Types.Tuple tys; pat_loc = loc }, env
  | Constraint (p, te) ->
    let pat_t, env = infer_pattern env p in
    let expected = Infer_type_expr.infer_type_scheme env te in
    unify_pat env loc pat_t.pat_ty expected;
    { pat_desc = Constraint (pat_t, expected); pat_ty = pat_t.pat_ty; pat_loc = loc }, env

and unify_pat env loc t1 t2 =
  try Unify.unify env t1 t2 with
  | Unify.Unification_error (_ty1, _ty2, msg) ->
    raise (Infer_error.type_error loc (Printf.sprintf "%s" msg))
;;

(** Walk a typed pattern and return its binders, paired with their
    inferred types. Used by [let]/[val] handling to rebind the pattern's
    idents with polymorphic schemes after generalisation. *)
let rec pattern_bindings (pat : Typed_ast.pattern) =
  match pat.pat_desc with
  | Var ident -> [ ident, pat.pat_ty ]
  | Any | Lit _ -> []
  | Con (_, args) -> List.concat_map pattern_bindings args
  | Tuple args -> List.concat_map pattern_bindings args
  | Constraint (p, _) -> pattern_bindings p
;;
