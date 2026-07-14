(** Type system for Rox *)

[@@@coverage off]

(** Literal values. Mirrors [Ast.literal]: the semantic forms below are
    kept free of [Ast] types so the two layers can evolve
    independently. *)
type literal =
  | Int of int
  | Bool of bool
  | Unit
[@@deriving sexp, compare]

(** Semantic expression. Refinement bodies are elaborated from [Ast.expr]
    into this form: identifiers are resolved to stamped [Ident.t] values
    and every node carries its inferred type. *)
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
    stamped idents and the pattern's inferred type attached. The
    [Constraint] case from the AST is elaborated away — once the type
    has been checked there is nothing for the semantic form to do with
    the annotation. *)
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
  { id : int (** Unique identifier *)
  ; mutable binding : ty option (** Unification state *)
  ; mutable level : Level.t (** For let-polymorphism *)
  }

(** Universal (generalized) type variables *)
and univar =
  { uid : int (** Unique id, from same counter as type_var *)
  ; mutable subst : ty option (** For instantiation (transient) *)
  }

(** A type constructor application, with mutable expansion for aliases *)
and constr =
  { id : Ident.type_ident
  ; args : ty list
  ; mutable expansion : ty option (** Cached alias expansion *)
  }

(** Internal type representation.

    [Refine] carries a refinement [{v : τ | φ}] through the type system.
    Type operations (unification, generalization, …) treat refinements as
    transparent — i.e. [τ] and [{v : τ | φ}] behave identically — but the
    refinement is preserved for printing and, later, subtyping.

    Defined last in the mutual-recursion block so that [Types.Var] and
    [Types.Tuple] default to the [ty] constructors under OCaml's
    constructor disambiguation. *)
and ty =
  | Var of type_var (** Unification variable *)
  | Univar of univar (** Universal (generalized) variable *)
  | Constr of constr (** Type constructor with arguments: int, 'a list *)
  | Arrow of ty * ty (** Function type *)
  | Tuple of ty list (** Tuple type *)
  | Refine of string * ty * formula (** Refinement type [{v : τ | φ}] *)
[@@deriving sexp, compare]

(** Type schemes for polymorphism *)
type scheme =
  { quantified : univar list (** Forall 'a 'b. ... *)
  ; body : ty (** The type body *)
  }
[@@deriving sexp, compare]

[@@@coverage on]

(** Create a Constr type *)
let constr id args = Constr { id; args; expansion = None }

(** Global counter for generating fresh type variables *)
let type_var_counter = ref 0

(** Reset the type variable counter (for testing) *)
let reset_type_var_counter () = type_var_counter := 0

(** Create a fresh type variable record at the given level *)
let fresh_type_var level =
  let id = !type_var_counter in
  incr type_var_counter;
  { id; binding = None; level }
;;

(** Create a fresh type variable at the given level *)
let fresh_var level : ty = Var (fresh_type_var level)

(** Create a polymorphic type scheme *)
let poly quantified body = { quantified; body }

(** Create a monomorphic type scheme (no quantified variables) *)
let mono ty = poly [] ty

(** Create a fresh universal variable *)
let fresh_univar () =
  let uid = !type_var_counter in
  incr type_var_counter;
  let uv = { uid; subst = None } in
  uv
;;

(** Follow type variable bindings to the representative *)
let rec repr (t : ty) =
  match t with
  | Var ({ binding = Some ty; _ } as tvar) ->
    let ty' = repr ty in
    if ty' != ty then tvar.binding <- Some ty';
    ty'
  | ty -> ty
;;

(** Peel refinements off the outside of a type. Used by unification and
    other structural operations that treat refinements as transparent. *)
let rec strip_refine ty =
  match repr ty with
  | Refine (_, inner, _) -> strip_refine inner
  | ty -> ty
;;
