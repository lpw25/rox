(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string
exception Scope_escape of Ident.type_ident

(** Copy a type, replacing Univar nodes where subst is set.
    Preserves physical sharing where possible. *)
let rec copy ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Univar uv ->
    (match uv.subst with
     | Some subst -> subst
     | None -> ty)
  | Types.Var _ -> ty
  | Types.Constr { constr_args = []; _ } -> ty
  | Types.Constr { constr_id; constr_args; _ } ->
    let constr_args_copy = List.map copy constr_args in
    if List.for_all2 ( == ) constr_args constr_args_copy
    then ty
    else Types.constr constr_id constr_args_copy
  | Types.Arrow (t1, t2) ->
    let t1_copy = copy t1 in
    let t2_copy = copy t2 in
    if t1_copy == t1 && t2_copy == t2 then ty else Types.Arrow (t1_copy, t2_copy)
  | Types.Tuple ts ->
    let ts_copy = List.map copy ts in
    if List.for_all2 ( == ) ts ts_copy then ty else Types.Tuple ts_copy
;;

(** Substitute each univar in [params] with the corresponding type in
    [args], returning a freshly-built copy of [body]. *)
let substitute params args body =
  if params = []
  then body
  else (
    List.iter2 (fun (uv : Types.univar) arg -> uv.subst <- Some arg) params args;
    let result = copy body in
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) params;
    result)
;;

(** Expand a type alias. Substitutes the constr_args for the type_params
    in the alias body, caching the result in the expansion field. *)
let expand_alias (c : Types.constr) (type_params : Types.univar list) (body : Types.ty) =
  match c.expansion with
  | Some ty -> ty
  | None ->
    let result = substitute type_params c.constr_args body in
    c.expansion <- Some result;
    result
;;

(** Try to expand a Constr node if it is an alias. Returns the expansion
    or None if it's not an alias. *)
let try_expand env (c : Types.constr) =
  match Env.find_type c.constr_id env with
  | info ->
    (match info.type_kind with
     | Env.Alias body -> Some (expand_alias c info.type_params body)
     | Env.Abstract | Env.Variant _ -> None)
  | exception Not_found -> assert false [@coverage off]
;;

(** Expand a type if it is an alias Constr, recursively until it can
    no longer be expanded. *)
let rec expand_head env ty =
  match ty with
  | Types.Constr c ->
    (match try_expand env c with
     | Some expanded -> expand_head env expanded
     | None -> ty)
  | _ -> ty
;;

(** Result of the occurs check. *)
type occurs_result =
  | Absent (** Variable does not occur *)
  | Absent_after_expansion of Types.ty
  (** Variable does not occur after alias expansion *)
  | Present (** Variable occurs (infinite type error) *)

(** Simple structural check: does the variable occur anywhere in the type? *)
let rec occurs_check (tvar : Types.type_var) ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tv -> tvar.id = tv.id
  | Types.Univar _ -> false
  | Types.Constr c -> List.exists (occurs_check tvar) c.constr_args
  | Types.Arrow (t1, t2) -> occurs_check tvar t1 || occurs_check tvar t2
  | Types.Tuple ts -> List.exists (occurs_check tvar) ts
;;

exception Occurs

(** Try to return a type with all occurrences of [tvar] eliminated by
    expanding aliases. Raises [Occurs] if an occurrence cannot be
    removed. Only expands aliases where needed to eliminate the variable. *)
let rec expand_occurrences env (tvar : Types.type_var) ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tv -> if tvar.id = tv.id then raise Occurs else ty
  | Types.Univar _ -> ty
  | Types.Constr c ->
    (try
       Types.constr c.constr_id (List.map (expand_occurrences env tvar) c.constr_args)
     with
     | Occurs ->
       (match try_expand env c with
        | Some expanded -> expand_occurrences env tvar expanded
        | None -> raise Occurs))
  | Types.Arrow (t1, t2) ->
    Types.Arrow (expand_occurrences env tvar t1, expand_occurrences env tvar t2)
  | Types.Tuple ts -> Types.Tuple (List.map (expand_occurrences env tvar) ts)
;;

(** Check if a type variable occurs in a type. If it does not occur
    structurally, returns [Absent]. If it does, tries to eliminate the
    occurrence via alias expansion, returning [Absent_after_expansion]
    with the minimally-expanded type, or [Present] if it cannot be
    eliminated. *)
let occurs env (tvar : Types.type_var) ty =
  if not (occurs_check tvar ty)
  then Absent
  else (
    match expand_occurrences env tvar ty with
    | expanded -> Absent_after_expansion expanded
    | exception Occurs -> Present)
;;

(** Update levels of type variables for let-polymorphism.
    Also checks that type constructor identifiers do not escape their scope.
    If a scope escape is found under a type alias, expands the alias and
    returns the expanded type so the caller can use it as the binding. *)
let update_level env (tvar : Types.type_var) ty =
  let rec loop target_level ty =
    let ty = Types.repr ty in
    match ty with
    | Types.Var tv when Level.(tv.level > target_level) ->
      tv.level <- target_level;
      ty
    | Types.Var _ -> ty
    | Types.Univar _ -> ty
    | Types.Constr c ->
      (try
         if Level.(Ident.scope c.constr_id > target_level)
         then raise (Scope_escape c.constr_id);
         let new_args = loop_list target_level c.constr_args in
         if new_args == c.constr_args then ty else Types.constr c.constr_id new_args
       with
       | Scope_escape _ as exn ->
         (match try_expand env c with
          | Some expanded -> loop target_level expanded
          | None -> raise exn))
    | Types.Arrow (t1, t2) ->
      let t1' = loop target_level t1 in
      let t2' = loop target_level t2 in
      if t1' == t1 && t2' == t2 then ty else Types.Arrow (t1', t2')
    | Types.Tuple ts ->
      let ts' = loop_list target_level ts in
      if ts' == ts then ty else Types.Tuple ts'
  and loop_list target_level tyl =
    match tyl with
    | [] -> []
    | ty :: tys ->
      let ty' = loop target_level ty in
      let tys' = loop_list target_level tys in
      if ty' == ty && tys' == tys then tyl else ty' :: tys'
  in
  loop tvar.level ty
;;

let unify_var env ~orig_t1 ~orig_t2 (tv : Types.type_var) t =
  assert (Env.bound_variable tv env);
  let t =
    match occurs env tv t with
    | Present ->
      raise (Unification_error (orig_t1, orig_t2, "Occurs check failed (infinite type)"))
    | Absent -> t
    | Absent_after_expansion expanded -> expanded
  in
  let t =
    try update_level env tv t with
    | Scope_escape id ->
      raise
        (Unification_error
           (orig_t1, orig_t2, Printf.sprintf "Type %s escapes its scope" (Ident.name id)))
  in
  tv.binding <- Some t
;;

(** Unify two types *)
let rec unify env t1 t2 =
  if t1 == t2
  then ()
  else (
    let t1 = Types.repr t1 in
    let t2 = Types.repr t2 in
    if t1 == t2
    then ()
    else (
      (* First short-circuit some cases that don't need expansion *)
      match t1, t2 with
      | Types.Var tv1, Types.Var tv2 when tv1.id = tv2.id ->
        assert (Env.bound_variable tv1 env && Env.bound_variable tv2 env) [@coverage off]
      | Types.Var tv, t | t, Types.Var tv -> unify_var env ~orig_t1:t1 ~orig_t2:t2 tv t
      | Types.Constr c1, Types.Constr c2
        when c1.constr_args = [] && Ident.equal c1.constr_id c2.constr_id ->
        assert (Env.bound_ident c1.constr_id env);
        assert (c2.constr_args = [])
      | _ ->
        (* Now do expansion *)
        let t1 = Types.repr (expand_head env t1) in
        let t2 = Types.repr (expand_head env t2) in
        (match t1, t2 with
         | Types.Var tv1, Types.Var tv2 when tv1.id = tv2.id ->
           assert (Env.bound_variable tv1 env && Env.bound_variable tv2 env)
         | Types.Var tv, t | t, Types.Var tv -> unify_var env ~orig_t1:t1 ~orig_t2:t2 tv t
         | Types.Constr c1, Types.Constr c2 when Ident.equal c1.constr_id c2.constr_id ->
           assert (Env.bound_ident c1.constr_id env);
           List.iter2 (fun t1 t2 -> unify env t1 t2) c1.constr_args c2.constr_args
         | Types.Arrow (a1, r1), Types.Arrow (a2, r2) ->
           unify env a1 a2;
           unify env r1 r2
         | Types.Tuple ts1, Types.Tuple ts2 ->
           if List.length ts1 <> List.length ts2
           then raise (Unification_error (t1, t2, "Tuple arity mismatch"))
           else List.iter2 (unify env) ts1 ts2
         | Types.Univar uv1, Types.Univar uv2 when uv1.uid = uv2.uid -> ()
         | Types.Univar _, _ | _, Types.Univar _ ->
           raise (Unification_error (t1, t2, "Type mismatch"))
         | _ -> raise (Unification_error (t1, t2, "Type mismatch")))))
;;

(** Generalize a type into a type scheme.
    Walks the type and replaces unification variables not bound by the
    environment with universal variables, using marking to avoid duplicates. *)
let generalize env ty =
  let ty = Types.repr ty in
  let quantified = ref [] in
  let rec walk ty =
    let ty = Types.repr ty in
    match ty with
    | Types.Var tvar when not (Env.bound_variable tvar env) ->
      let uv = { Types.uid = tvar.id; subst = None } in
      tvar.binding <- Some (Types.Univar uv);
      quantified := uv :: !quantified
    | Types.Var _ -> ()
    | Types.Univar _ -> ()
    | Types.Constr { constr_args; _ } -> List.iter walk constr_args
    | Types.Arrow (t1, t2) ->
      walk t1;
      walk t2
    | Types.Tuple ts -> List.iter walk ts
  in
  walk ty;
  let quantified = List.rev !quantified in
  Types.poly quantified ty
;;

(** Instantiate a type scheme with fresh type variables.
    Uses the [subst] field on univars to avoid building an association list. *)
let instantiate env scheme =
  if scheme.Types.quantified = []
  then scheme.body
  else (
    List.iter
      (fun (uv : Types.univar) -> uv.subst <- Some (Env.fresh_var env))
      scheme.quantified;
    let result = copy scheme.body in
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) scheme.quantified;
    result)
;;

(** Instantiate a constructor by looking up the type_params from its
    parent type and using them to create fresh copies of con_arg/con_result. *)
let instantiate_constructor env (con_info : Ident.constructor_ident Env.constructor_info) =
  (* Find the parent type to get the type_params (univars) *)
  let type_id =
    match Types.repr con_info.con_result with
    | Types.Constr { constr_id; _ } -> constr_id
    | _ -> assert false [@coverage off]
  in
  let type_info = Env.find_type type_id env in
  if type_info.type_params = []
  then con_info.con_arg, con_info.con_result
  else (
    (* Set subst on each univar to a fresh var *)
    List.iter
      (fun (uv : Types.univar) -> uv.subst <- Some (Env.fresh_var env))
      type_info.type_params;
    let fresh_arg = Option.map copy con_info.con_arg in
    let fresh_result = copy con_info.con_result in
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) type_info.type_params;
    fresh_arg, fresh_result)
;;

module For_testing = struct
  exception Scope_escape = Scope_escape

  type nonrec occurs_result = occurs_result =
    | Absent
    | Absent_after_expansion of Types.ty
    | Present

  let copy = copy
  let occurs = occurs
  let update_level = update_level
end
