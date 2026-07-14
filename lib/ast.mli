(** Abstract Syntax Tree for the Rox language *)

(** Source location information for error reporting *)
type location =
  { line_start : int
  ; col_start : int
  ; line_end : int
  ; col_end : int
  ; filename : string
  }
[@@deriving sexp, compare]

(** Dummy location for testing *)
val dummy_loc : location

(** Annotate AST nodes with source locations *)
type 'a located =
  { value : 'a
  ; loc : location
  }
[@@deriving sexp, compare]

(** Literal values *)
type literal =
  | Int of int
  | Bool of bool
  | Unit
[@@deriving sexp, compare]

(** Type expressions, patterns, expressions, and formulas form a mutually
    recursive family: refinement types [{v : τ | φ}] embed formulas;
    formulas embed expressions (as atoms and as equality arguments);
    expressions embed patterns; patterns embed type expressions via
    [Constraint]. *)

type type_expr =
  | Var of string
  | Con of string * type_expr list
  | Arrow of string option * type_expr * type_expr
  (** Function type [τ → σ] or dependent [(x : τ) → σ]. The [string option]
      is the optional binder name ([None] for non-dependent). *)
  | Tuple of type_expr list
  | Refine of string * type_expr * formula located
  (** Refinement type [{v : τ | φ}]. [φ] is a formula whose atoms must
      type-check at [bool] under [v : τ] (well-formedness is checked in
      phase 4 of the refinement-types plan). *)

and pattern =
  | Var of string
  | Any
  | Lit of literal
  | Con of string * pattern located list
  (** Constructor pattern. [[]] is a 0-ary constructor (no parens in source);
      [[p]] is a 1-arg constructor (parenthesised as [C (p)]); multi-arg
      constructors carry one sub-pattern per component. *)
  | Tuple of pattern located list
  | Constraint of pattern located * type_expr

and expr =
  | Var of string
  | Lit of literal
  | App of expr located * expr located
  | Fun of pattern located * expr located
  | Let of pattern located * pattern located list * expr located * expr located
  | Let_rec of string * pattern located list * expr located * expr located
  | Tuple of expr located list
  | Con of string * expr located list
  (** Constructor application. [[]] = zero-arg, [[e]] = one arg (written
      [C (e)] in source), multi-arg carries one expression per component. *)
  | If of expr located * expr located * expr located
  | Match of expr located * (pattern located * expr located) list
  | Constraint of expr located * type_expr

(** Refinement-predicate formula grammar, matching [docs/refinements.md].
    Atoms are bool-typed Rox expressions; [F_eq] is the logical
    (polymorphic) equality distinct from the language-level [=]. *)
and formula =
  | Atom of expr located
  | Eq of expr located * expr located
  | And of formula located * formula located
  | Or of formula located * formula located
  | Not of formula located
  | Implies of formula located * formula located
[@@deriving sexp, compare]

(** Variance annotation on a type parameter. [None] means "infer". *)
type variance =
  | Strictly_covariant
  | Covariant
  | Contravariant
  | Bivariant
[@@deriving sexp, compare]

(** A type parameter with an optional variance annotation. *)
type type_param =
  { variance : variance option
  ; name : string
  }
[@@deriving sexp, compare]

(** One component of a constructor's payload. [name = Some x] binds [x]
    for use in later components and in their refinement predicates. *)
type con_component =
  { name : string option
  ; ty : type_expr
  }
[@@deriving sexp, compare]

(** Type constructor declaration. [arg] is the (possibly empty) list of
    payload components. A single [{ name = None; _ }] component is the
    common "[C of τ]" form; multiple components form a product. *)
type constructor_decl =
  { name : string
  ; arg : con_component list
  }
[@@deriving sexp, compare]

(** The body of a type declaration *)
type type_decl_kind =
  | Variant of constructor_decl list
  | Alias of type_expr
[@@deriving sexp, compare]

(** Type declaration *)
type type_decl =
  { name : string
  ; params : type_param list
  ; kind : type_decl_kind
  }
[@@deriving sexp, compare]

(** Value declaration *)
type val_decl =
  | Bind of
      { pat : pattern located
      ; body : expr located
      }
  | Fun of
      { is_rec : bool
      ; name : string
      ; params : pattern located list
      ; body : expr located
      }
[@@deriving sexp, compare]

(** Top-level declarations *)
type declaration =
  | Type of type_decl located
  | Val of val_decl located
[@@deriving sexp, compare]

(** A program is a list of declarations *)
type program = declaration list [@@deriving sexp, compare]

(** Pretty-print a program for testing (simple sexp output) *)
val show_program : program -> string
