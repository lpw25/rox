(** Identifiers with unique stamps for different namespaces *)

[@@@coverage off]

(** Common identifier structure with name and unique stamp *)
type 'a t =
  { name : string (** Original name from source *)
  ; stamp : int (** Unique stamp *)
  ; scope : Level.t (** Scope level (environment level at definition time) *)
  ; namespace : 'a (** Phantom type for namespace *)
  }
[@@deriving sexp, compare]

(** Namespace markers *)
type value_namespace = Value_namespace [@@deriving sexp, compare]

type type_namespace = Type_namespace [@@deriving sexp, compare]
type constructor_namespace = Constructor_namespace [@@deriving sexp, compare]

(** Specific identifier types for each namespace *)
type value_ident = value_namespace t [@@deriving sexp, compare]

type type_ident = type_namespace t [@@deriving sexp, compare]
type constructor_ident = constructor_namespace t [@@deriving sexp, compare]

[@@@coverage on]

(** Global counters for generating unique stamps *)
let value_counter = ref 0

let type_counter = ref 0
let constructor_counter = ref 0

(** Reset counters (for testing) *)
let reset_counters () =
  value_counter := 0;
  type_counter := 0;
  constructor_counter := 0
;;

(** Create a fresh value identifier *)
let create_value ~scope name =
  let stamp = !value_counter in
  incr value_counter;
  { name; stamp; scope; namespace = Value_namespace }
;;

(** Create a fresh type identifier *)
let create_type ~scope name =
  let stamp = !type_counter in
  incr type_counter;
  { name; stamp; scope; namespace = Type_namespace }
;;

(** Create a fresh constructor identifier *)
let create_constructor ~scope name =
  let stamp = !constructor_counter in
  incr constructor_counter;
  { name; stamp; scope; namespace = Constructor_namespace }
;;

(** Get the name of an identifier *)
let name t = t.name

(** Get the stamp of an identifier *)
let stamp t = t.stamp

(** Get the scope of an identifier *)
let scope t = t.scope

(** Compare identifiers by stamp (for use in maps/sets) *)
let equal t1 t2 = t1.stamp = t2.stamp

module Map = struct
  module M = Map.Make (Int)

  type 'a t = (string * 'a) M.t

  let empty = M.empty
  let add ident value map = M.add (stamp ident) (name ident, value) map
  let find ident map = snd (M.find (stamp ident) map)
  let find_opt ident map = Option.map snd (M.find_opt (stamp ident) map)
end
