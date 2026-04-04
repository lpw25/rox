(** Unification, generalization, and instantiation for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Check if a type variable occurs in a type (for occurs check) *)
val occurs : Types.type_var -> Types.ty -> bool

(** Update levels of type variables for let-polymorphism *)
val update_level : int -> Types.ty -> unit

(** Unify two types *)
val unify : Types.ty -> Types.ty -> unit

(** Generalize a type into a type scheme *)
val generalize : int -> Types.ty -> Types.scheme

(** Instantiate a type scheme with fresh type variables *)
val instantiate : Types.scheme -> Types.ty

(** Check if two types are equal (after following bindings) *)
val equal_types : Types.ty -> Types.ty -> bool
