(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Check if a type variable occurs in a type (for occurs check) *)
let rec occurs (tvar : Types.type_var) ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tvar' -> tvar.id = tvar'.id
  | Types.Univar _ -> false
  | Types.Constr (_, args) -> List.exists (occurs tvar) args
  | Types.Arrow (t1, t2) -> occurs tvar t1 || occurs tvar t2
  | Types.Tuple ts -> List.exists (occurs tvar) ts
;;

(** Update levels of type variables for let-polymorphism *)
let rec update_level target_level ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var tvar when tvar.level > target_level -> tvar.level <- target_level
  | Types.Var _ -> ()
  | Types.Univar _ -> ()
  | Types.Constr (_, args) ->
    (* CR: The identifiers of constructors should have a [scope] that
       represents their position in the environment (essentially it is
       the level of the environment at the point they are defined). We
       should be checking here that the scope of the identifier is still
       earlier than the [target_level] so that type identifiers do not
       escape their scope. *)
    List.iter (update_level target_level) args
  | Types.Arrow (t1, t2) ->
    update_level target_level t1;
    update_level target_level t2
  | Types.Tuple ts -> List.iter (update_level target_level) ts
;;

(** Unify two types *)
let rec unify t1 t2 =
  let t1 = Types.repr t1 in
  let t2 = Types.repr t2 in
  match t1, t2 with
  | Types.Var tv1, Types.Var tv2 when tv1.id = tv2.id -> ()
  | Types.Var tv, t | t, Types.Var tv ->
    if occurs tv t
    then raise (Unification_error (t1, t2, "Occurs check failed (infinite type)"))
    else (
      update_level tv.level t;
      tv.binding <- Some t)
  | Types.Univar uv1, Types.Univar uv2 when uv1.uid = uv2.uid -> ()
  | Types.Univar _, _ | _, Types.Univar _ ->
    raise (Unification_error (t1, t2, "Type mismatch"))
  | Types.Constr (id1, args1), Types.Constr (id2, args2) ->
    if not (Ident.equal id1 id2)
    then raise (Unification_error (t1, t2, "Type mismatch"))
    else if List.length args1 <> List.length args2
    then raise (Unification_error (t1, t2, "Type constructor arity mismatch"))
    else List.iter2 unify args1 args2
  | Types.Arrow (a1, r1), Types.Arrow (a2, r2) ->
    unify a1 a2;
    unify r1 r2
  | Types.Tuple ts1, Types.Tuple ts2 ->
    if List.length ts1 <> List.length ts2
    then raise (Unification_error (t1, t2, "Tuple arity mismatch"))
    else List.iter2 unify ts1 ts2
  | _ -> raise (Unification_error (t1, t2, "Type mismatch"))
;;

(** Generalize a type into a type scheme.
    Walks the type and replaces unification variables with level > [level]
    with universal variables, using marking to avoid duplicates. *)
let generalize level ty =
  let ty = Types.repr ty in
  let quantified = ref [] in
  let rec walk ty =
    let ty = Types.repr ty in
    match ty with
    | Types.Var tvar when tvar.level > level ->
      let uv = { Types.uid = tvar.id; subst = None } in
      tvar.binding <- Some (Types.Univar uv);
      quantified := uv :: !quantified
    | Types.Var _ -> ()
    | Types.Univar _ -> ()
    | Types.Constr (_, args) -> List.iter walk args
    | Types.Arrow (t1, t2) -> walk t1; walk t2
    | Types.Tuple ts -> List.iter walk ts
  in
  walk ty;
  { Types.quantified = List.rev !quantified; body = ty }
;;

(** Instantiate a type scheme with fresh type variables.
    Uses the [subst] field on univars to avoid building an association list. *)
let instantiate scheme =
  if scheme.Types.quantified = [] then scheme.body
  else begin
    List.iter (fun (uv : Types.univar) ->
      uv.subst <- Some (Types.fresh_var ())
    ) scheme.quantified;
    let rec copy ty =
      match ty with
      | Types.Univar uv ->
        (match uv.subst with
         | Some ty -> ty
         | None -> ty)
      | Types.Var { binding = Some ty; _ } -> copy ty
      | Types.Var _ -> ty
      | Types.Constr (_, []) -> ty
      | Types.Constr (id, args) ->
        let args' = List.map copy args in
        if List.for_all2 (==) args args' then ty
        else Types.Constr (id, args')
      | Types.Arrow (t1, t2) ->
        let t1' = copy t1 in
        let t2' = copy t2 in
        if t1' == t1 && t2' == t2 then ty
        else Types.Arrow (t1', t2')
      | Types.Tuple ts ->
        let ts' = List.map copy ts in
        if List.for_all2 (==) ts ts' then ty
        else Types.Tuple ts'
    in
    let result = copy scheme.body in
    List.iter (fun (uv : Types.univar) -> uv.subst <- None) scheme.quantified;
    result
  end
;;

(** Check if two types are equal (after following bindings) *)
let rec equal_types t1 t2 =
  let t1 = Types.repr t1 in
  let t2 = Types.repr t2 in
  match t1, t2 with
  | Types.Var tv1, Types.Var tv2 -> tv1.id = tv2.id
  | Types.Univar uv1, Types.Univar uv2 -> uv1.uid = uv2.uid
  | Types.Constr (id1, args1), Types.Constr (id2, args2) ->
    Ident.equal id1 id2
    && List.length args1 = List.length args2
    && List.for_all2 equal_types args1 args2
  | Types.Arrow (a1, r1), Types.Arrow (a2, r2) ->
    equal_types a1 a2 && equal_types r1 r2
  | Types.Tuple ts1, Types.Tuple ts2 ->
    List.length ts1 = List.length ts2 && List.for_all2 equal_types ts1 ts2
  | _ -> false
;;
