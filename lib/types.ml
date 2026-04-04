(* CR: This file needs an mli file. Never make an ml file without an mli file. *)

(** Type system for Rox *)

(** Type variables with mutable bindings for unification *)
type type_var =
  { id : int (** Unique identifier *)
  ; mutable binding : ty option (** Unification state *)
  ; mutable level : int (** For let-polymorphism *)
  }

(** Internal type representation *)
and ty =
  | Var of type_var (** Unification variable *)
  | Con of Ident.type_ident (** Type constructor: int, bool, unit *)
  (* CR: Rename [Con] to [Constr] because that is the name I'm used to. *)
  | Arrow of ty * ty (** Function type *)
  | Tuple of ty list (** Tuple type *)
  | App of ty list * Ident.type_ident (** Type application: 'a list *)
                       [@@deriving sexp, compare]
(* CR: Rather than having a separate [App] type former, let's just include
   application as part of the [Con] case, because only constructors can be applied. *)

(** Type schemes for polymorphism *)
type scheme =
  { quantified : type_var list (** Forall 'a 'b. ... *)
  ; body : ty (** The type body *)
  }
[@@deriving sexp, compare]

(** Global counter for generating fresh type variables *)
let type_var_counter = ref 0

(** Global level for let-polymorphism *)
let current_level = ref 0
(* CR: Rather than tracking the current level as global state we
   can actually make it part of the typing environment. Really
   levels represent positions in the typing environment, so it
   is clearer if the current level is stored in the environment.
   This means various inference algorithms e.g. generalization
   need start taking the environment as a parameter. Those algorithms
   should move into the Unify modules. *)

(** Reset the type variable counter (for testing) *)
let reset_type_var_counter () = type_var_counter := 0

(** Reset the level (for testing) *)
let reset_level () = current_level := 0

(** Enter a new level (for let-polymorphism) *)
let enter_level () = incr current_level

(** Exit a level (for let-polymorphism) *)
let exit_level () = decr current_level

(** Get the current level *)
let get_current_level () = !current_level

(** Create a fresh type variable *)
let fresh_var () =
  let id = !type_var_counter in
  incr type_var_counter;
  Var { id; binding = None; level = !current_level }
;;

(** Create multiple fresh type variables *)
let fresh_vars n =
  let rec loop acc = function
    | 0 -> List.rev acc
    | n -> loop (fresh_var () :: acc) (n - 1)
  in
  loop [] n
;;

(** Follow type variable bindings to the representative *)
let rec repr = function
  | Var { binding = Some ty; _ } -> repr ty
  | ty -> ty
;;
(* CR: [repr] should compress chains of [binding]s. If the recursive call to [repr]
   returns anything other than [ty] the [binding] field of the var should be updated
   to point straight to that. *)

(* CR: The next three functions are about printing types. There
   should be a separate [Print] module for the printing logic. *)

(** Assign sequential print names ('a, 'b, ...) to type variables.
    Names are assigned in left-to-right order of first occurrence. *)
let name_of_index i =
  if i < 26
  then "'" ^ String.make 1 (Char.chr (Char.code 'a' + i))
  else "'" ^ string_of_int i
;;

(** Collect all free type variables in order of first occurrence *)
let rec collect_vars_in_order acc ty =
  let ty = repr ty in
  match ty with
  | Var { id; binding = None; _ } ->
    if List.mem_assoc id acc then acc else acc @ [ (id, List.length acc) ]
  | Var { binding = Some _; _ } -> acc
  | Con _ -> acc
  | Arrow (t1, t2) ->
    let acc = collect_vars_in_order acc t1 in
    collect_vars_in_order acc t2
  | Tuple ts -> List.fold_left collect_vars_in_order acc ts
  | App (args, _) -> List.fold_left collect_vars_in_order acc args
;;

(** String representation of a type, assigning fresh names to variables *)
let string_of_ty ty =
  let var_names = collect_vars_in_order [] ty in
  let rec go ty =
    let ty = repr ty in
    match ty with
    | Var { id; binding = None; _ } ->
      (match List.assoc_opt id var_names with
       | Some idx -> name_of_index idx
       | None -> "'" ^ string_of_int id)
    | Var { binding = Some _; _ } -> failwith "unreachable: repr should have followed binding"
    | Con ident -> Ident.name ident
    | Arrow (t1, t2) ->
      let s1 =
        match repr t1 with
        | Arrow _ -> "(" ^ go t1 ^ ")"
        | _ -> go t1
      in
      s1 ^ " -> " ^ go t2
    | Tuple ts ->
      String.concat " * " (List.map (fun t ->
        match repr t with
        | Arrow _ -> "(" ^ go t ^ ")"
        | _ -> go t
      ) ts)
    | App (args, ident) ->
      let name = Ident.name ident in
      (match args with
       | [] -> name
       | [ arg ] ->
         (match repr arg with
          | Arrow _ | Tuple _ -> "(" ^ go arg ^ ") " ^ name
          | _ -> go arg ^ " " ^ name)
       | args ->
         let arg_str =
           String.concat ", "
             (List.map
                (fun t ->
                  match repr t with
                  | Arrow _ | Tuple _ -> "(" ^ go t ^ ")"
                  | _ -> go t)
                args)
         in
         "(" ^ arg_str ^ ") " ^ name)
  in
  go ty
;;

(* CR: The occurs check is part of unification, this function should
   live in the [Unify] module. *)

(** Check if a type variable occurs in a type (for occurs check) *)
let rec occurs tvar ty =
  let ty = repr ty in
  match ty with
  | Var tvar' -> tvar.id = tvar'.id
  | Con _ -> false
  | Arrow (t1, t2) -> occurs tvar t1 || occurs tvar t2
  | Tuple ts -> List.exists (occurs tvar) ts
  | App (args, _) -> List.exists (occurs tvar) args
;;

(* CR: Please rename this to [update_level] as that is the name I am
   used to. It should also be moved to [Unify] as it is part of
   unification. *)
(** Adjust levels of type variables for let-polymorphism *)
let rec adjust_level target_level ty =
  let ty = repr ty in
  match ty with
  | Var tvar when tvar.level > target_level -> tvar.level <- target_level
  | Var _ -> ()
  | Con _ -> ()
      (* CR: The identifiers of constructors should have a [scope] that
         represents their position in the environment (essentially it is
         the level of the environment at the point they are defined). We
         should be checking here that the scope of the identifier is still
         earlier than the [target_level] so that type identifiers do not
         escape their scope. *)
  | Arrow (t1, t2) ->
    adjust_level target_level t1;
    adjust_level target_level t2
  | Tuple ts -> List.iter (adjust_level target_level) ts
  | App (args, _) -> List.iter (adjust_level target_level) args
;;

(* CR: This should be moved to [unify] *)
(** Generalize a type into a type scheme *)
let generalize level ty =
  let ty = repr ty in
  let rec collect_vars ty =
    let ty = repr ty in
    match ty with
    | Var tvar when tvar.level > level && Option.is_none tvar.binding -> [ tvar ]
      (* CR: Rather than checking the binding field here, it should ignore it (or assert
         that it is none) because [repr] already made sure there was no binding. *)
    | Var _ -> []
    | Con _ -> []
    | Arrow (t1, t2) -> collect_vars t1 @ collect_vars t2
    | Tuple ts -> List.concat_map collect_vars ts
    | App (args, _) -> List.concat_map collect_vars args
  in
  let vars = collect_vars ty in
  (* Remove duplicates *)
  let rec remove_dups seen = function
    | [] -> []
    | v :: vs ->
      if List.exists (fun v' -> v.id = v'.id) seen
      then remove_dups seen vs
      else v :: remove_dups (v :: seen) vs
  in
  (* CR: Rather than needing to remove duplicates after collecting the variables, we should
     mark all variables that have been generalized, and avoid recording duplicates in the
     first place. The way we should mark the variables is we should add binding from the
     unification variable to a *universal variable* -- which we should represent differently
     from unification variables. We should have a [Univar] constructor in the [ty] type. It
     should be an immutable type, but with a unique [id] -- which can come from the same
     counter as is used of unification variables. *)
  let quantified = remove_dups [] vars in
  { quantified; body = ty }
;;

(* CR: This should be moved to [unify] *)
(* CR: Rather than using an assocaition list let's add an extra mutable
   field to universal variables called [subst] that we mutate to point
   to the fresh unification variable then we mutate it back after we've
   done the instantiation. Let's also avoid copying nodes in the tree if
   they are not changed by the substitution. *)
(** Instantiate a type scheme with fresh type variables *)
let instantiate scheme =
  let subst =
    List.map (fun tvar -> tvar.id, fresh_var ()) scheme.quantified
  in
  let rec subst_ty ty =
    let ty = repr ty in
    match ty with
    | Var tvar ->
      (match List.assoc_opt tvar.id subst with
       | Some ty' -> ty'
       | None -> ty)
    | Con _ -> ty
    | Arrow (t1, t2) -> Arrow (subst_ty t1, subst_ty t2)
    | Tuple ts -> Tuple (List.map subst_ty ts)
    | App (args, name) -> App (List.map subst_ty args, name)
  in
  subst_ty scheme.body
;;

(* CR: This should be moved to [unify] *)
(** Check if two types are equal (after following bindings) *)
let rec equal_types t1 t2 =
  let t1 = repr t1 in
  let t2 = repr t2 in
  match t1, t2 with
  | Var tv1, Var tv2 -> tv1.id = tv2.id
  | Con id1, Con id2 -> Ident.equal id1 id2
  | Arrow (a1, r1), Arrow (a2, r2) -> equal_types a1 a2 && equal_types r1 r2
  | Tuple ts1, Tuple ts2 ->
    List.length ts1 = List.length ts2 && List.for_all2 equal_types ts1 ts2
  | App (args1, id1), App (args2, id2) ->
    Ident.equal id1 id2
    && List.length args1 = List.length args2
    && List.for_all2 equal_types args1 args2
  | _ -> false
;;

