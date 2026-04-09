(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Unify two types, expanding type aliases as needed *)
val unify : Env.t -> Types.ty -> Types.ty -> unit

(** Generalize a type into a type scheme. Replaces unification variables
    not bound by the environment with universal variables. *)
val generalize : Env.t -> Types.ty -> Types.scheme

(** Instantiate a type scheme with fresh type variables at the environment's level *)
val instantiate : Env.t -> Types.scheme -> Types.ty

(** Instantiate a constructor, returning (fresh_arg option, fresh_result) *)
val instantiate_constructor
  :  Env.t
  -> Ident.constructor_ident Env.constructor_info
  -> Types.ty option * Types.ty
