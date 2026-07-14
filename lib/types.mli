(** Type system for Rox *)

(** Literal values. Mirrors [Ast.literal]: the semantic forms below are
    kept free of [Ast] types so the two layers can evolve
    independently. *)
type literal =
  | Int of int
  | Bool of bool
  | Unit
[@@deriving sexp, compare]

(** Semantic expression. Refinement bodies are elaborated from
    [Ast.expr] into this form — names resolved to stamped idents, each
    node carrying its inferred type. *)
type expr =
  { desc : expr_desc
  ; ty : ty
  }

and expr_desc =
  | Var of Ident.value_ident
  | Lit of literal
  | App of expr * expr
  | Tuple of expr list
  | Con of Ident.constructor_ident * expr list
  | If of expr * expr * expr
  | Fun of pattern * expr
  | Let of pattern * expr * expr
  | Let_rec of Ident.value_ident * expr * expr
  | Match of expr * (pattern * expr) list

(** Semantic pattern. Mirrors [Ast.pattern] but with names resolved to
    stamped idents and the inferred type attached. [Constraint] is
    elaborated away. *)
and pattern =
  { pat_desc : pattern_desc
  ; pat_ty : ty
  }

and pattern_desc =
  | Var of Ident.value_ident
  | Any
  | Lit of literal
  | Con of Ident.constructor_ident * pattern list
  | Tuple of pattern list

(** Refinement-predicate formula. Atoms are [bool]-typed semantic
    expressions; [Eq] is the logical (polymorphic) equality, distinct
    from the language-level [=]. *)
and formula =
  | Atom of expr
  | Eq of expr * expr
  | And of formula * formula
  | Or of formula * formula
  | Not of formula
  | Implies of formula * formula

(** Type variables with mutable bindings for unification *)
and type_var =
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
  { id : Ident.type_ident
  ; args : ty list
  ; mutable expansion : ty option
  }

(** Internal type representation. [Refine] carries [{v : τ | φ}] through
    the type system; all type operations treat refinements as
    transparent, but they are preserved for printing.

    Defined last in the mutual-recursion block so [Types.Var] and
    [Types.Tuple] default to the [ty] constructors under OCaml's
    constructor disambiguation. *)
and ty =
  | Var of type_var
  | Univar of univar
  | Constr of constr
  | Arrow of ty * ty
  | Tuple of ty list
  | Refine of string * ty * formula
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

(** Follow type variable bindings to the representative. Does not peel
    refinements — see [strip_refine] for that. *)
val repr : ty -> ty

(** Like [repr], but also peels [Refine] off the outside. Used by
    unification and other structural operations that treat refinements
    as transparent. *)
val strip_refine : ty -> ty
