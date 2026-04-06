(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Check if a type variable occurs in a type (for occurs check) *)
let rec occurs (tvar : Types.type_var) ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tvar' -> tvar.id = tvar'.id
  | Types.Univar _ -> false
  | Types.Constr { constr_args; _ } -> List.exists (occurs tvar) constr_args
  | Types.Arrow (t1, t2) -> occurs tvar t1 || occurs tvar t2
  | Types.Tuple ts -> List.exists (occurs tvar) ts
;;

(* CR: The occurs check can sometimes be resolved by expanding a
   [Constr] if it is a type like type 'a t = int. The occurs check
   should account for this case by trying to expand if it finds an
   occurence under a type constructor. There should be tests
   demonstrating this case. *)

exception Scope_escape of Ident.type_ident

(** Update levels of type variables for let-polymorphism.
    Also checks that type constructor identifiers do not escape their scope. *)
let rec update_level target_level ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tvar when tvar.level > target_level -> tvar.level <- target_level
  | Types.Var _ -> ()
  | Types.Univar _ -> ()
  | Types.Constr { constr_id; constr_args; _ } ->
    if Ident.scope constr_id > target_level then raise (Scope_escape constr_id);
    List.iter (update_level target_level) constr_args
  | Types.Arrow (t1, t2) ->
    update_level target_level t1;
    update_level target_level t2
  | Types.Tuple ts -> List.iter (update_level target_level) ts
;;

(* CR: Scope escapes can sometimes be resolved by expanding a [Constr]
   if it is a type like type 'a t = int. The update_level should account
   for this case by trying to expand if it finds a scope escape under a
   type constructor. There should be tests demonstrating this case. *)

(** Copy a type, replacing Univar nodes where subst is set.
    Preserves physical sharing where possible. *)
let rec copy ty =
  match ty with
  | Types.Univar uv ->
    (match uv.subst with
     | Some ty -> ty
     | None -> ty)
  | Types.Var { binding = Some ty; _ } -> copy ty
  | Types.Var _ -> ty
  | Types.Constr { constr_args = []; _ } -> ty
  | Types.Constr { constr_id; constr_args; _ } ->
    let args' = List.map copy constr_args in
    if List.for_all2 ( == ) constr_args args' then ty else Types.constr constr_id args'
  | Types.Arrow (t1, t2) ->
    let t1' = copy t1 in
    let t2' = copy t2 in
    if t1' == t1 && t2' == t2 then ty else Types.Arrow (t1', t2')
  | Types.Tuple ts ->
    let ts' = List.map copy ts in
    if List.for_all2 ( == ) ts ts' then ty else Types.Tuple ts'
;;

(** Expand a type alias. Substitutes the constr_args for the scheme's
    quantified variables in the scheme body, caching the result in the
    expansion field of the constr. *)
let expand_alias (c : Types.constr) (scheme : Types.scheme) =
  match c.expansion with
  | Some ty -> ty
  | None ->
    List.iter2
      (fun (uv : Types.univar) arg -> uv.subst <- Some arg)
      scheme.quantified
      c.constr_args;
    let result = copy scheme.body in
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) scheme.quantified;
    c.expansion <- Some result;
    result
;;

(** Try to expand a Constr node if it is an alias. Returns the expansion
    or None if it's not an alias. *)
let try_expand env (c : Types.constr) =
  match Env.find_type c.constr_id env with
  | info ->
    (match info.type_kind with
     | Env.Alias scheme -> Some (expand_alias c scheme)
     | Env.Abstract | Env.Variant _ -> None)
  | exception Not_found ->
    (* CR: This should be `assert false`: types should always be bound
       in the environment if we might expand them. If this assertion
       triggers then you should try to fix the environment at the point
       where it triggers. *)
    None
;;

let expand_head env t = failwith "Not implemented"
(* CR: This function should expand a [ty] if it is a [Constr] node that
   can be expanded, recursively until it can no longer be expanded. *)

let unify_var env tv t =
  assert (Env.bound_variable tv env);
  if occurs tv t
  then raise (Unification_error (t1, t2, "Occurs check failed (infinite type)"))
  else (
    (try update_level tv.level t with
     | Scope_escape id ->
       raise
         (Unification_error
            (t1, t2, Printf.sprintf "Type %s escapes its scope" (Ident.name id))));
    tv.binding <- Some t)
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
        assert (Env.bound_variable tv1 env && Env.bound_variable tv2 env)
      | Types.Var tv, t | t, Types.Var tv -> unify_var env tv t
      | Types.Constr c1, Types.Constr c2
        when c1.constr_args = [] && Ident.equal c1.constr_id c2.constr_id ->
        assert (Env.bound_ident c1.constr_id env);
        assert (c2.constr_args = [])
      | _ ->
        (* Now do expansion *)
        let t1 = expand_head env t1 in
        let t2 = expand_head env t2 in
        (match t1, t2 with
         | Types.Var tv1, Types.Var tv2 when tv1.id = tv2.id ->
           assert (Env.bound_variable tv1 env && Env.bound_variable tv2 env)
         | Types.Var tv, t | t, Types.Var tv -> unify_var env tv t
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

(** Handle the case where the left side is a non-alias Constr *)
and unify_non_alias env t1 t2 =
  match t2 with
  | Types.Constr c2 ->
    (match try_expand env c2 with
     | Some t2' -> unify env t1 t2'
     | None -> raise (Unification_error (t1, t2, "Type mismatch")))
  | _ -> raise (Unification_error (t1, t2, "Type mismatch"))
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
  { Types.quantified = List.rev !quantified; body = ty }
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
    copy scheme.body;
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) scheme.quantified)
;;
