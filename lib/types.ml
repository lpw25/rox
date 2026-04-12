(** Type system for Rox *)

[@@@coverage off]

(** Type variables with mutable bindings for unification *)
type type_var =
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
  { constr_id : Ident.type_ident
  ; constr_args : ty list
  ; mutable expansion : ty option (** Cached alias expansion *)
  }

(** Internal type representation *)
and ty =
  | Var of type_var (** Unification variable *)
  | Univar of univar (** Universal (generalized) variable *)
  | Constr of constr (** Type constructor with arguments: int, 'a list *)
  | Arrow of ty * ty (** Function type *)
  | Tuple of ty list (** Tuple type *)
[@@deriving sexp, compare]

(** Type schemes for polymorphism *)
type scheme =
  { quantified : univar list (** Forall 'a 'b. ... *)
  ; body : ty (** The type body *)
  }
[@@deriving sexp, compare]

[@@@coverage on]

(** Create a Constr type *)
let constr id args = Constr { constr_id = id; constr_args = args; expansion = None }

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
let fresh_var level = Var (fresh_type_var level)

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
let rec repr = function
  | Var ({ binding = Some ty; _ } as tvar) ->
    let ty' = repr ty in
    if ty' != ty then tvar.binding <- Some ty';
    ty'
  | ty -> ty
;;
