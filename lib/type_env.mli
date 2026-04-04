(** Typing environment *)

(** Information about a value binding *)
type 'id value_info =
  { value_ident : 'id
  ; value_scheme : Types.scheme
  }

(** Information about a constructor *)
type 'id constructor_info =
  { con_ident : 'id
  ; con_type_ident : Ident.type_ident
  ; con_scheme : Types.scheme
  ; con_has_arg : bool
  }

(** Kind of type definition *)
type type_kind =
  | Abstract
  | Variant of Ident.constructor_ident constructor_info list

(** Information about a type definition *)
type 'id type_info =
  { type_ident : 'id
  ; type_params : Types.type_var list
  ; type_kind : type_kind
  }

(** The typing environment *)
type t

(** Empty environment *)
val empty : t

(** Add a value binding, creating a fresh identifier *)
val add_value : string value_info -> t -> Ident.value_ident value_info * t

(** Update a value binding with an existing identifier *)
val set_value : Ident.value_ident value_info -> t -> t

(** Add a type definition, creating a fresh identifier *)
val add_type : string type_info -> t -> Ident.type_ident type_info * t

(** Update the kind of an existing type definition *)
val set_type_kind : Ident.type_ident -> type_kind -> t -> t

(** Add a constructor, creating a fresh identifier *)
val add_constructor :
  string constructor_info -> t -> Ident.constructor_ident constructor_info * t

(** Record a user-visible binding for display *)
val add_user_binding : string -> Types.ty -> t -> t

(** Lookup a value by identifier *)
val find_value : Ident.value_ident -> t -> Ident.value_ident value_info

(** Lookup a value by identifier (option) *)
val find_value_opt : Ident.value_ident -> t -> Ident.value_ident value_info option

(** Lookup a type by identifier *)
val find_type : Ident.type_ident -> t -> Ident.type_ident type_info

(** Lookup a constructor by identifier *)
val find_constructor :
  Ident.constructor_ident -> t -> Ident.constructor_ident constructor_info

(** Lookup a value by name *)
val lookup_value : string -> t -> Ident.value_ident value_info option

(** Lookup a type by name *)
val lookup_type : string -> t -> Ident.type_ident type_info option

(** Lookup a constructor by name *)
val lookup_constructor :
  string -> t -> Ident.constructor_ident constructor_info option

(** Print user-defined bindings *)
val print_env : t -> unit
