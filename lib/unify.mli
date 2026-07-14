(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Unify two types, expanding type aliases as needed *)
val unify : Env.t -> Types.ty -> Types.ty -> unit

(** Expand a type if its head is a [Constr] alias, recursively until it
    can no longer be expanded. Returns the input type otherwise. *)
val expand_head : Env.t -> Types.ty -> Types.ty

(** [substitute params args body] returns a copy of [body] with each
    type parameter in [params] replaced by the corresponding type in
    [args]. *)
val substitute : (Types.univar * Variance.t) list -> Types.ty list -> Types.ty -> Types.ty

(** [lift env ty] lowers the level of every variable in [ty] to [env]'s
    level, ensuring [ty] is well-formed in [env]. Behaves like unifying
    [ty] with a fresh variable of [env]. Returns the type, possibly with
    aliases expanded to resolve scope escapes. *)
val lift : Env.t -> Types.ty -> Types.ty

(** Generalize a type into a type scheme. Replaces unification variables
    not bound by the environment with universal variables. *)
val generalize : Env.t -> Types.ty -> Types.scheme

(** Instantiate a type scheme with fresh type variables at the environment's level *)
val instantiate : Env.t -> Types.scheme -> Types.ty

(** Instantiate a constructor, returning the list of fresh argument
    types and the fresh result type. *)
val instantiate_constructor
  :  Env.t
  -> Ident.constructor_ident Env.constructor_info
  -> Types.ty list * Types.ty

(** Exposed for unit testing *)
module For_testing : sig
  exception Scope_escape of Ident.type_ident

  (** Result of the occurs check. *)
  type occurs_result =
    | Absent
    | Absent_after_expansion of Types.ty
    | Present

  (** Copy a type, replacing Univar nodes where subst is set.
      Preserves physical sharing where possible. *)
  val copy : Types.ty -> Types.ty

  (** Check if a type variable occurs in a type. Returns the expanded
      type when alias expansion was needed to eliminate the occurrence. *)
  val occurs : Env.t -> Types.type_var -> Types.ty -> occurs_result

  (** Update levels of type variables for let-polymorphism.
      Returns the type (possibly with aliases expanded to resolve scope
      escapes). Raises Scope_escape if a type constructor escapes its
      scope and cannot be resolved by expansion. *)
  val update_level : Env.t -> Types.type_var -> Types.ty -> Types.ty
end
