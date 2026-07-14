(** Abstract Syntax Tree for the Rox language *)

[@@@coverage off]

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
let dummy_loc =
  { line_start = 0; col_start = 0; line_end = 0; col_end = 0; filename = "" }
;;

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

(** Type expressions, patterns, and expressions form a mutually recursive
    family: refinement types embed expressions; expressions embed patterns;
    patterns embed type expressions. *)

type type_expr =
  | Var of string
  | Con of string * type_expr list
  | Arrow of string option * type_expr * type_expr
  | Tuple of type_expr list
  | Refine of string * type_expr * formula located

and pattern =
  | Var of string
  | Any
  | Lit of literal
  | Con of string * pattern located list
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
  | If of expr located * expr located * expr located
  | Match of expr located * (pattern located * expr located) list
  | Constraint of expr located * type_expr

and formula =
  | Atom of expr located
  | Eq of expr located * expr located
  | And of formula located * formula located
  | Or of formula located * formula located
  | Not of formula located
  | Implies of formula located * formula located
[@@deriving sexp, compare]

type variance =
  | Strictly_covariant
  | Covariant
  | Contravariant
  | Bivariant
[@@deriving sexp, compare]

type type_param =
  { variance : variance option
  ; name : string
  }
[@@deriving sexp, compare]

type con_component =
  { name : string option
  ; ty : type_expr
  }
[@@deriving sexp, compare]

type constructor_decl =
  { name : string
  ; arg : con_component list
  }
[@@deriving sexp, compare]

type type_decl_kind =
  | Variant of constructor_decl list
  | Alias of type_expr
[@@deriving sexp, compare]

type type_decl =
  { name : string
  ; params : type_param list
  ; kind : type_decl_kind
  }
[@@deriving sexp, compare]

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

type declaration =
  | Type of type_decl located
  | Val of val_decl located
[@@deriving sexp, compare]

type program = declaration list [@@deriving sexp, compare]

[@@@coverage on]

let show_program prog = Sexplib0.Sexp.to_string_hum (sexp_of_program prog)
