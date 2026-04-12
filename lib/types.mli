(** Type system for Rox *)

(** Type variables with mutable bindings for unification *)
type type_var =
  { id : int
  ; mutable binding : ty option
  ; mutable level : Level.t
  }

(** Universal (generalized) type variables *)
and univar =
  { uid : int
  ; mutable subst : ty option
  }

(** A type constructor application, with mutable expansion for aliases *)
and constr =
  { constr_id : Ident.type_ident
  ; constr_args : ty list
  ; mutable expansion : ty option
  }

(** Internal type representation *)
and ty =
  | Var of type_var
  | Univar of univar
  | Constr of constr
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

(** Create a Constr type *)
val constr : Ident.type_ident -> ty list -> ty

(** Create a polymorphic type scheme *)
val poly : univar list -> ty -> scheme

(** Create a monomorphic type scheme (no quantified variables) *)
val mono : ty -> scheme

(** Create a fresh universal variable *)
val fresh_univar : unit -> univar

(** Create a fresh type variable record at the given level *)
val fresh_type_var : Level.t -> type_var

(** Create a fresh type variable at the given level *)
val fresh_var : Level.t -> ty

(** Follow type variable bindings to the representative *)
val repr : ty -> ty
