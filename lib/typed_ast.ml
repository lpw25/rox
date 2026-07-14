(** Type-annotated abstract syntax tree.

    Mirrors [Ast]'s expression language — same shapes, including the
    surface-only forms ([Constraint] nodes, the parameter sugar on
    [Let]/[Let_rec]) — but with names resolved to stamped [Ident]
    values and every node carrying its inferred type. Produced by
    [Infer_expr]/[Infer_pattern]; [Sem_elab] translates it into the
    semantic form ([Types.expr]) without doing any type-checking of
    its own. Locations are retained: this is still a syntactic form,
    and later passes (e.g. VC generation) report errors against it. *)

[@@@coverage off]

type pattern =
  { pat_desc : pattern_desc
  ; pat_ty : Types.ty
  ; pat_loc : Ast.location
  }

and pattern_desc =
  | Var of Ident.value_ident
  | Any
  | Lit of Ast.literal
  | Con of Ident.constructor_ident * pattern list
  | Tuple of pattern list
  | Constraint of pattern * Types.ty

and expr =
  { desc : expr_desc
  ; ty : Types.ty
  ; loc : Ast.location
  }

and expr_desc =
  | Var of Ident.value_ident
  | Lit of Ast.literal
  | App of expr * expr
  | Fun of pattern * expr
  | Let of pattern * pattern list * expr * expr
  | Let_rec of Ident.value_ident * pattern list * expr * expr
  | Tuple of expr list
  | Con of Ident.constructor_ident * expr list
  | If of expr * expr * expr
  | Match of expr * (pattern * expr) list
  | Constraint of expr * Types.ty
[@@deriving sexp, compare]

(** Refinement-predicate formula, type-checked. Atoms have type [bool];
    the two sides of an [Eq] share a type. *)
type formula =
  | Atom of expr
  | Eq of expr * expr
  | And of formula * formula
  | Or of formula * formula
  | Not of formula
  | Implies of formula * formula
[@@deriving sexp, compare]

[@@@coverage on]
