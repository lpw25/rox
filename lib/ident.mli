(** Identifiers with unique stamps for different namespaces *)

(** Common identifier structure with name and unique stamp *)
type 'a t =
  { name : string
  ; stamp : int
  ; namespace : 'a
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

(** Reset counters (for testing) *)
val reset_counters : unit -> unit

(** Create a fresh value identifier *)
val create_value : string -> value_ident

(** Create a fresh type identifier *)
val create_type : string -> type_ident

(** Create a fresh constructor identifier *)
val create_constructor : string -> constructor_ident

(** Get the name of an identifier *)
val name : 'a t -> string

(** Get the stamp of an identifier *)
val stamp : 'a t -> int

(** String representation for debugging *)
val to_string : 'a t -> string

(** Compare identifiers by stamp *)
val equal : 'a t -> 'b t -> bool

(** Hash function for identifiers *)
val hash : 'a t -> int

type 'a ident := 'a t

module Map : sig
  type 'a t

  val empty : 'a t
  val add : _ ident -> 'a -> 'a t -> 'a t
  val find : _ ident -> 'a t -> 'a
  val find_opt : _ ident -> 'a t -> 'a option
end
