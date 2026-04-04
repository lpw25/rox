(** Type system for Rox *)

(** Type variables with mutable bindings for unification *)
type type_var =
  { id : int (** Unique identifier *)
  ; mutable binding : ty option (** Unification state *)
  ; mutable level : int (** For let-polymorphism *)
  }

(** Universal (generalized) type variables *)
and univar =
  { uid : int (** Unique id, from same counter as type_var *)
  ; mutable subst : ty option (** For instantiation (transient) *)
  }

(** Internal type representation *)
and ty =
  | Var of type_var (** Unification variable *)
  | Univar of univar (** Universal (generalized) variable *)
  | Constr of Ident.type_ident * ty list (** Type constructor with arguments: int, 'a list *)
  | Arrow of ty * ty (** Function type *)
  | Tuple of ty list (** Tuple type *)
[@@deriving sexp, compare]

(** Type schemes for polymorphism *)
type scheme =
  { quantified : univar list (** Forall 'a 'b. ... *)
  ; body : ty (** The type body *)
  }
[@@deriving sexp, compare]

(** Global counter for generating fresh type variables *)
let type_var_counter = ref 0

(** Global level for let-polymorphism *)
let current_level = ref 0
(* CR: Rather than tracking the current level as global state we
   can actually make it part of the typing environment. Really
   levels represent positions in the typing environment, so it
   is clearer if the current level is stored in the environment.
   This means various inference algorithms e.g. generalization
   need start taking the environment as a parameter. Those algorithms
   should move into the Unify modules. *)

(** Reset the type variable counter (for testing) *)
let reset_type_var_counter () = type_var_counter := 0

(** Reset the level (for testing) *)
let reset_level () = current_level := 0

(** Enter a new level (for let-polymorphism) *)
let enter_level () = incr current_level

(** Exit a level (for let-polymorphism) *)
let exit_level () = decr current_level

(** Get the current level *)
let get_current_level () = !current_level

(** Create a fresh type variable *)
let fresh_var () =
  let id = !type_var_counter in
  incr type_var_counter;
  Var { id; binding = None; level = !current_level }
;;

(** Create multiple fresh type variables *)
let fresh_vars n =
  let rec loop acc = function
    | 0 -> List.rev acc
    | n -> loop (fresh_var () :: acc) (n - 1)
  in
  loop [] n
;;

(** Follow type variable bindings to the representative *)
let rec repr = function
  | Var ({ binding = Some ty; _ } as tvar) ->
    let ty' = repr ty in
    if ty' != ty then tvar.binding <- Some ty';
    ty'
  | Univar { subst = Some ty; _ } -> ty
  | ty -> ty
;;
