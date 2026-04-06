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
let dummy_loc =
  { line_start = 0; col_start = 0; line_end = 0; col_end = 0; filename = "" }
;;

(** Annotate AST nodes with source locations *)
type 'a located =
  { value : 'a
  ; loc : location
  }
[@@deriving sexp, compare]

(** Type expressions as written in source code *)
type type_expr =
  | Var of string (** Type variable: 'a *)
  | Con of string * type_expr list (** Type constructor: int, 'a list, ('a, 'b) result *)
  | Arrow of type_expr * type_expr (** Function type: t1 -> t2 *)
  | Tuple of type_expr list (** Tuple type: t1 * t2 * ... *)
[@@deriving sexp, compare]

(** Literal values *)
type literal =
  | Int of int (** Integer literal *)
  | Bool of bool (** Boolean literal *)
  | Unit (** Unit literal () *)
[@@deriving sexp, compare]

(** Patterns for pattern matching and let bindings *)
type pattern =
  | Var of string (** Variable binding: x *)
  | Any (** Wildcard: _ *)
  | Lit of literal (** Literal pattern: 42, true *)
  | Con of string * pattern located option (** Constructor pattern: Some p, None *)
  | Tuple of pattern located list (** Tuple pattern: (p1, p2, ...) *)
  | Constraint of pattern located * type_expr (** Type annotation: (p : t) *)
[@@deriving sexp, compare]

(** Expressions *)
type expr =
  | Var of string (** Variable reference: x *)
  | Lit of literal (** Literal: 42, true, () *)
  | App of expr located * expr located (** Application: e1 e2 *)
  | Fun of pattern located * expr located (** Lambda: fun p -> e *)
  | Let of pattern located * pattern located list * expr located * expr located
  (** Let binding: let p [p1 p2 ...] = e1 in e2 *)
  | Let_rec of string * pattern located list * expr located * expr located
  (** Recursive let: let rec f [p1 p2 ...] = e1 in e2 *)
  | Tuple of expr located list (** Tuple: (e1, e2, ...) *)
  | Con of string * expr located option (** Constructor: Some e, None *)
  | If of expr located * expr located * expr located
  (** Conditional: if e1 then e2 else e3 *)
  | Match of expr located * (pattern located * expr located) list
  (** Pattern match: match e with p1 -> e1 | p2 -> e2 *)
  | Constraint of expr located * type_expr (** Type annotation: (e : t) *)
[@@deriving sexp, compare]

(** Type constructor declaration *)
type constructor_decl =
  { con_name : string (** Constructor name *)
  ; con_arg : type_expr option (** Optional argument type *)
  }
[@@deriving sexp, compare]

(** The body of a type declaration *)
type type_decl_kind =
  | Variant of constructor_decl list (** Algebraic data type *)
  | Alias of type_expr (** Type alias: type t == type_expr *)
[@@deriving sexp, compare]

(** Type declaration *)
type type_decl =
  { type_name : string (** Type name *)
  ; type_params : string list (** Type parameters: ['a; 'b] *)
  ; type_kind : type_decl_kind (** Variant or alias *)
  }
[@@deriving sexp, compare]

(** Value declaration *)
type val_decl =
  { val_rec : bool (** Whether this is a recursive binding *)
  ; val_pat : pattern located (** The binding pattern *)
  ; val_params : pattern located list (** Function parameters (may be empty) *)
  ; val_body : expr located (** The expression body *)
  }
[@@deriving sexp, compare]
(* CR: Rather than a record, I think it would be better to have a variant
   type to distinguish the generic pattern case from the name with
   function parameters case, because recursion is only valid for the
   second of those. *)

(** Top-level declarations *)
type declaration =
  | Type of type_decl located (** Type definition *)
  | Val of val_decl located (** Value binding *)
[@@deriving sexp, compare]

(** A program is a list of declarations *)
type program = declaration list [@@deriving sexp, compare]

(** Pretty-print a program for testing (simple sexp output) *)
let show_program prog = Sexplib.Sexp.to_string_hum (sexp_of_program prog)
