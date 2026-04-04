(** Identifiers with unique stamps for different namespaces *)

(** Common identifier structure with name and unique stamp *)
type 'a t =
  { name : string (** Original name from source *)
  ; stamp : int (** Unique stamp *)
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
let create_value name =
  let stamp = !value_counter in
  incr value_counter;
  { name; stamp; namespace = Value_namespace }
;;

(** Create a fresh type identifier *)
let create_type name =
  let stamp = !type_counter in
  incr type_counter;
  { name; stamp; namespace = Type_namespace }
;;

(** Create a fresh constructor identifier *)
let create_constructor name =
  let stamp = !constructor_counter in
  incr constructor_counter;
  { name; stamp; namespace = Constructor_namespace }
;;

(** Get the name of an identifier *)
let name t = t.name

(** Get the stamp of an identifier *)
let stamp t = t.stamp

(** String representation for debugging *)
let to_string t = Printf.sprintf "%s/%d" t.name t.stamp

(** Compare identifiers by stamp (for use in maps/sets) *)
let equal t1 t2 = t1.stamp = t2.stamp

(** Hash function for identifiers *)
let hash t = Hashtbl.hash t.stamp
;;

module Map = struct
  module M = Map.Make(Int)

  type 'a t = (string * 'a) M.t

  let empty = M.empty

  let add ident value map =
    M.add (stamp ident) (name ident, value) map

  let find ident map =
    snd (M.find (stamp ident) map)

  let find_opt ident map =
    Option.map snd (M.find_opt (stamp ident) map)

end
