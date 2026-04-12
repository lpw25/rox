(** Information about a value binding *)
type 'id value_info =
  { value_ident : 'id
  ; value_scheme : Types.scheme
  }

(** Information about a constructor *)
type 'id constructor_info =
  { con_ident : 'id
  ; con_arg : Types.ty option
  (** Optional argument type (contains univars from type_params) *)
  ; con_result : Types.ty (** Result type (contains univars from type_params) *)
  }

(** Kind of type definition *)
type type_kind =
  | Abstract (** Abstract type *)
  | Variant of Ident.constructor_ident constructor_info list (** Algebraic data type *)
  | Alias of Types.ty (** The alias body (contains univars from type_params) *)

(** Information about a type definition *)
type 'id type_info =
  { type_ident : 'id
  ; type_params : Types.univar list
  ; type_kind : type_kind
  }

(** A user-visible binding for display *)
type user_binding =
  | User_value of
      { name : string
      ; scheme : Types.scheme
      }
  | User_constructor of
      { name : string
      ; con_info : Ident.constructor_ident constructor_info
      ; type_params : Types.univar list
      }

module String_map = Map.Make (String)

(** Environment mapping identifiers to type schemes *)
type t =
  { level : Level.t (** Current level for let-polymorphism *)
  ; values : Ident.value_ident value_info Ident.Map.t
  ; values_by_name : Ident.value_ident value_info String_map.t
  ; types : Ident.type_ident type_info Ident.Map.t
  ; types_by_name : Ident.type_ident type_info String_map.t
  ; constructors : Ident.constructor_ident constructor_info Ident.Map.t
  ; constructors_by_name : Ident.constructor_ident constructor_info String_map.t
  ; user_bindings : user_binding list
  (** User-defined bindings in declaration order, for printing *)
  }

(** Empty environment *)
let empty =
  { level = Level.zero
  ; values = Ident.Map.empty
  ; values_by_name = String_map.empty
  ; types = Ident.Map.empty
  ; types_by_name = String_map.empty
  ; constructors = Ident.Map.empty
  ; constructors_by_name = String_map.empty
  ; user_bindings = []
  }
;;

(** Create an environment with level incremented by one *)
let enter_level env = { env with level = Level.succ env.level }

(** Create a fresh type variable record at the environment's current level *)
let fresh_type_var env = Types.fresh_type_var env.level

(** Create a fresh type variable at the environment's current level *)
let fresh_var env = Types.fresh_var env.level

(** Check if a unification variable is bound by this environment
    (i.e. its level is at or below the environment's level,
    meaning it should NOT be generalized). *)
let bound_variable (tvar : Types.type_var) env = Level.(tvar.level <= env.level)

(** Check if an identifier's scope is bound by this environment *)
let bound_ident id env = Level.(Ident.scope id <= env.level)

(** Add a value binding, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_value (info : string value_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_value ~scope info.value_ident in
  let resolved = { value_ident = ident; value_scheme = info.value_scheme } in
  let env =
    { env with
      level = scope
    ; values = Ident.Map.add ident resolved env.values
    ; values_by_name = String_map.add info.value_ident resolved env.values_by_name
    }
  in
  resolved, env
;;

(** Update a value binding with an existing identifier. *)
let set_value (info : Ident.value_ident value_info) env =
  { env with
    values = Ident.Map.add info.value_ident info env.values
  ; values_by_name = String_map.add (Ident.name info.value_ident) info env.values_by_name
  }
;;

(** Add a type definition, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_type (info : string type_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_type ~scope info.type_ident in
  let resolved =
    { type_ident = ident; type_params = info.type_params; type_kind = info.type_kind }
  in
  let env =
    { env with
      level = scope
    ; types = Ident.Map.add ident resolved env.types
    ; types_by_name = String_map.add info.type_ident resolved env.types_by_name
    }
  in
  resolved, env
;;

(** Update an existing type definition's params and kind. *)
let set_type_kind ident type_params kind env =
  match Ident.Map.find_opt ident env.types with
  | None -> failwith "set_type_kind: type not found" [@coverage off]
  | Some info ->
    let updated = { info with type_params; type_kind = kind } in
    { env with
      types = Ident.Map.add ident updated env.types
    ; types_by_name = String_map.add (Ident.name ident) updated env.types_by_name
    }
;;

(** Add a constructor, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_constructor (info : string constructor_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_constructor ~scope info.con_ident in
  let resolved =
    { con_ident = ident; con_arg = info.con_arg; con_result = info.con_result }
  in
  let env =
    { env with
      level = scope
    ; constructors = Ident.Map.add ident resolved env.constructors
    ; constructors_by_name =
        String_map.add info.con_ident resolved env.constructors_by_name
    }
  in
  resolved, env
;;

(** Record a user-visible value binding for display *)
let add_user_value name scheme env =
  { env with user_bindings = env.user_bindings @ [ User_value { name; scheme } ] }
;;

(** Record a user-visible constructor binding for display *)
let add_user_constructor con_info type_params env =
  let name = Ident.name con_info.con_ident in
  { env with
    user_bindings =
      env.user_bindings @ [ User_constructor { name; con_info; type_params } ]
  }
;;

(** Lookup a value by identifier *)
let find_value ident env = Ident.Map.find ident env.values

(** Lookup a value by identifier (option) *)
let find_value_opt ident env = Ident.Map.find_opt ident env.values

(** Lookup a type by identifier *)
let find_type ident env = Ident.Map.find ident env.types

(** Lookup a constructor by identifier *)
let find_constructor ident env = Ident.Map.find ident env.constructors

(** Lookup a value by name *)
let lookup_value name env = String_map.find_opt name env.values_by_name

(** Lookup a type by name *)
let lookup_type name env = String_map.find_opt name env.types_by_name

(** Lookup a constructor by name *)
let lookup_constructor name env = String_map.find_opt name env.constructors_by_name

(** Print user-defined bindings *)
let print_env env =
  List.iter
    (fun binding ->
      match binding with
      | User_value { name; scheme } ->
        Printf.printf "%s : %s\n" name (Print.string_of_ty scheme.body)
      | User_constructor { name; con_info; type_params } ->
        (* Build the display type from con_arg/con_result/type_params *)
        let ty =
          match con_info.con_arg with
          | None -> con_info.con_result
          | Some arg -> Types.Arrow (arg, con_info.con_result)
        in
        (* Set subst on type_params to fresh print names, print, then reset *)
        let scheme = Types.poly type_params ty in
        Printf.printf "%s : %s\n" name (Print.string_of_ty scheme.body))
    env.user_bindings
;;
