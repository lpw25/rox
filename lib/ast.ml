(* CR: This file needs an mli file. Never make an ml file without an mli file. *)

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

(** Helper to create located values *)
let locate ~loc value = { value; loc }

(** Helper to create located values with dummy location *)
let locate_dummy value = { value; loc = dummy_loc }

(** Type expressions as written in source code *)
type type_expr =
  | Var of string (** Type variable: 'a *)
  | Con of string (** Type constructor: int, bool, unit *)
  | Arrow of type_expr * type_expr (** Function type: t1 -> t2 *)
  | Tuple of type_expr list (** Tuple type: t1 * t2 * ... *)
  | App of type_expr list * string (** Type application: 'a list, ('a, 'b) result *)
[@@deriving sexp, compare]
(* CR: Let's merge the [App] case into the [Con] case because only constructors can be applied. *)

(** Literal values *)
type literal =
  | Int of int (** Integer literal *)
  | Bool of bool (** Boolean literal *)
  | Unit (** Unit literal () *)
[@@deriving sexp, compare]

(** Binary operators *)
type binop =
  | Add (** + *)
  | Sub (** - *)
  | Mul (** * *)
  | Div (** / *)
  | Int_eq (** = (integer equality) *)
  | Int_neq (** <> (integer inequality) *)
  | Int_lt (** < *)
  | Int_le (** <= *)
  | Int_gt (** > *)
  | Int_ge (** >= *)
  | And (** && *)
  | Or (** || *)
[@@deriving sexp, compare]
(* CR: Rather than a separate type for these binops let's just treat
   them as ordinary identifiers in the AST *)

(** String representation of binary operators *)
let string_of_binop = function
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Int_eq -> "="
  | Int_neq -> "<>"
  | Int_lt -> "<"
  | Int_le -> "<="
  | Int_gt -> ">"
  | Int_ge -> ">="
  | And -> "&&"
  | Or -> "||"
;;

(** Patterns for pattern matching and let bindings *)
type pattern =
  | Var of string (** Variable binding: x *)
  | Wild (** Wildcard: _ *) (* CR: Please rename to [Any] as that is what I am used to. *)
  | Lit of literal (** Literal pattern: 42, true *)
  | Con of string * pattern located option
      (** Constructor pattern: Some p, None *)
  | Tuple of pattern located list (** Tuple pattern: (p1, p2, ...) *)
[@@deriving sexp, compare]

(** Expressions *)
type expr =
  | Var of string (** Variable reference: x *)
  | Lit of literal (** Literal: 42, true, () *)
  | App of expr located * expr located (** Application: e1 e2 *)
  | Fun of pattern located * expr located (** Lambda: fun p -> e *)
  | Let of pattern located * expr located * expr located
      (** Let binding: let p = e1 in e2 *)
      (* CR: Let bindings should also support having parameters to give
         a more convenient syntax for defining local functions. *)
  | Let_rec of string * expr located * expr located
      (** Recursive let: let rec f = e1 in e2 *)
      (* CR: Recursive let bindings should also support having
         parameters to give a more convenient syntax for defining local
         recursive functions. *)
  | Tuple of expr located list (** Tuple: (e1, e2, ...) *)
  | Con of string * expr located option (** Constructor: Some e, None *)
  | If of expr located * expr located * expr located
      (** Conditional: if e1 then e2 else e3 *)
  | Match of expr located * (pattern located * expr located) list
      (** Pattern match: match e with p1 -> e1 | p2 -> e2 *)
  | Binop of binop * expr located * expr located (** Binary operation: e1 + e2 *)
[@@deriving sexp, compare]
(* CR: Let's also support type annotations on expressions and patterns. Don't forget to
   put tests for them in the testsuite. *)

(** Type constructor declaration *)
type constructor_decl =
  { con_name : string (** Constructor name *)
  ; con_arg : type_expr option (** Optional argument type *)
  }
[@@deriving sexp, compare]

(** Type declaration *)
type type_decl =
  { type_name : string (** Type name *)
  ; type_params : string list (** Type parameters: ['a; 'b] *)
  ; constructors : constructor_decl list (** List of constructors *)
  }
[@@deriving sexp, compare]

(** Top-level declarations *)
type declaration =
  | Type of type_decl located (** Type definition *)
  | Val of pattern located * expr located (** Value binding: val p = e *)
  | Val_fun of string * pattern located list * expr located
      (** Function binding: val f x y = e *)
  | Val_rec of string * pattern located list * expr located
      (** Recursive function: val rec f x y = e *)
[@@deriving sexp, compare]

(** A program is a list of declarations *)
type program = declaration list [@@deriving sexp, compare]

(** Pretty-print a program for testing (simple sexp output) *)
let show_program prog = Sexplib.Sexp.to_string_hum (sexp_of_program prog)
