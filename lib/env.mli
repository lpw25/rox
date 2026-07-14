(** Typing environment *)

(** Information about a value binding *)
type 'id value_info =
  { ident : 'id
  ; scheme : Types.scheme
  }

(** Information about a constructor *)
type 'id constructor_info =
  { ident : 'id
  ; args : Types.ty list
  (** Argument types in order ([] = 0-ary). Each carries univars from the
      enclosing type's params. *)
  ; result : Types.ty
  (** Result type (contains univars from the enclosing type's params) *)
  }

(** Kind of type definition *)
type type_kind =
  | Abstract
  | Variant of Ident.constructor_ident constructor_info list
  | Alias of Types.ty (** The alias body (contains univars from [params]) *)

(** Information about a type definition. *)
type 'id type_info =
  { ident : 'id
  ; params : (Types.univar * Variance.t) list
  ; kind : type_kind
  }

(** The typing environment *)
type t

(** Empty environment *)
val empty : t

(** The identifier of the built-in [int] type *)
val int_ident : Ident.type_ident

(** The identifier of the built-in [bool] type *)
val bool_ident : Ident.type_ident

(** The identifier of the built-in [unit] type *)
val unit_ident : Ident.type_ident

(** The initial environment, binding the built-in types and operations *)
val initial : t

(** Create an environment with level incremented by one *)
val enter_level : t -> t

(** Create a fresh type variable record at the environment's current level *)
val fresh_type_var : t -> Types.type_var

(** Create a fresh type variable at the environment's current level *)
val fresh_var : t -> Types.ty

(** Check if a unification variable is bound by this environment
    (i.e. it should NOT be generalized). *)
val bound_variable : Types.type_var -> t -> bool

(** Check if an identifier's scope is bound by this environment *)
val bound_ident : _ Ident.t -> t -> bool

(** Add a value binding, creating a fresh identifier *)
val add_value : string value_info -> t -> Ident.value_ident value_info * t

(** Update a value binding with an existing identifier *)
val set_value : Ident.value_ident value_info -> t -> t

(** Add a type definition, creating a fresh identifier *)
val add_type : string type_info -> t -> Ident.type_ident type_info * t

(** Update an existing type definition's params and kind *)
val set_type_kind
  :  Ident.type_ident
  -> (Types.univar * Variance.t) list
  -> type_kind
  -> t
  -> t

(** Update an existing type definition's parameter variances. *)
val set_type_variance : Ident.type_ident -> Variance.t list -> t -> t

(** Add a constructor, creating a fresh identifier *)
val add_constructor
  :  string constructor_info
  -> t
  -> Ident.constructor_ident constructor_info * t

(** A user-visible binding for display *)
type user_binding =
  | User_value of
      { name : string
      ; scheme : Types.scheme
      }
  | User_constructor of
      { name : string
      ; info : Ident.constructor_ident constructor_info
      ; params : Types.univar list
      }
  | User_type of
      { name : string
      ; params : (Types.univar * Variance.t) list
      }

(** Record a user-visible value binding for display *)
val add_user_value : string -> Types.scheme -> t -> t

(** Record a user-visible constructor binding for display *)
val add_user_constructor
  :  Ident.constructor_ident constructor_info
  -> Types.univar list
  -> t
  -> t

(** Record a user-visible type definition for display *)
val add_user_type : name:string -> params:(Types.univar * Variance.t) list -> t -> t

(** Lookup a value by identifier *)
val find_value : Ident.value_ident -> t -> Ident.value_ident value_info

(** Lookup a value by identifier (option) *)
val find_value_opt : Ident.value_ident -> t -> Ident.value_ident value_info option

(** Lookup a type by identifier *)
val find_type : Ident.type_ident -> t -> Ident.type_ident type_info

(** Lookup a constructor by identifier *)
val find_constructor
  :  Ident.constructor_ident
  -> t
  -> Ident.constructor_ident constructor_info

(** Lookup a value by name *)
val lookup_value : string -> t -> Ident.value_ident value_info option

(** Lookup a type by name *)
val lookup_type : string -> t -> Ident.type_ident type_info option

(** Lookup a constructor by name *)
val lookup_constructor : string -> t -> Ident.constructor_ident constructor_info option

(** Print user-defined bindings *)
val print_env : t -> unit
