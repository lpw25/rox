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

(** Create a fresh type variable at the given level *)
val fresh_var : int -> ty

(** Follow type variable bindings to the representative *)
val repr : ty -> ty
