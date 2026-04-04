(** Type system for Rox *)

(** Type variables with mutable bindings for unification *)
type type_var =
  { id : int
  ; mutable binding : ty option
  ; mutable level : int
  }

(** Universal (generalized) type variables *)
and univar =
  { uid : int
  ; mutable subst : ty option
  }

(** Internal type representation *)
and ty =
  | Var of type_var
  | Univar of univar
  | Constr of Ident.type_ident * ty list
  | Arrow of ty * ty
  | Tuple of ty list
[@@deriving sexp, compare]

(** Type schemes for polymorphism *)
type scheme =
  { quantified : univar list
  ; body : ty
  }
[@@deriving sexp, compare]

(** Reset the type variable counter (for testing) *)
val reset_type_var_counter : unit -> unit

(** Reset the level (for testing) *)
val reset_level : unit -> unit

(** Enter a new level (for let-polymorphism) *)
val enter_level : unit -> unit

(** Exit a level (for let-polymorphism) *)
val exit_level : unit -> unit

(** Get the current level *)
val get_current_level : unit -> int

(** Create a fresh type variable *)
val fresh_var : unit -> ty

(** Create multiple fresh type variables *)
val fresh_vars : int -> ty list

(** Follow type variable bindings to the representative *)
val repr : ty -> ty
