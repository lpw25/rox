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

(** Type expressions as written in source code *)
type type_expr =
  | Var of string
  | Con of string * type_expr list
  | Arrow of type_expr * type_expr
  | Tuple of type_expr list
[@@deriving sexp, compare]

(** Literal values *)
type literal =
  | Int of int
  | Bool of bool
  | Unit
[@@deriving sexp, compare]

(** Patterns for pattern matching and let bindings *)
type pattern =
  | Var of string
  | Any
  | Lit of literal
  | Con of string * pattern located option
  | Tuple of pattern located list
  | Constraint of pattern located * type_expr
[@@deriving sexp, compare]

(** Expressions *)
type expr =
  | Var of string
  | Lit of literal
  | App of expr located * expr located
  | Fun of pattern located * expr located
  | Let of pattern located * pattern located list * expr located * expr located
  | Let_rec of string * pattern located list * expr located * expr located
  | Tuple of expr located list
  | Con of string * expr located option
  | If of expr located * expr located * expr located
  | Match of expr located * (pattern located * expr located) list
  | Constraint of expr located * type_expr
[@@deriving sexp, compare]

(** Type constructor declaration *)
type constructor_decl =
  { con_name : string
  ; con_arg : type_expr option
  }
[@@deriving sexp, compare]

(** The body of a type declaration *)
type type_decl_kind =
  | Variant of constructor_decl list
  | Alias of type_expr
[@@deriving sexp, compare]

(** Type declaration *)
type type_decl =
  { type_name : string
  ; type_params : string list
  ; type_kind : type_decl_kind
  }
[@@deriving sexp, compare]

(** Value declaration *)
type val_decl =
  | Val_bind of
      { val_pat : pattern located
      ; val_body : expr located
      }
  | Val_fun of
      { val_rec : bool
      ; val_name : string
      ; val_params : pattern located list
      ; val_body : expr located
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
