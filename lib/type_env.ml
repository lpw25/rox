(** Information about a value binding *)
type 'id value_info =
  { value_ident : 'id
  ; value_scheme : Types.scheme
  }

(** Information about a constructor *)
type 'id constructor_info =
  { con_ident : 'id
  ; con_type_ident : Ident.type_ident (** The type this constructor belongs to *)
  ; con_scheme : Types.scheme (** Generalized type scheme for the full constructor type *)
  ; con_has_arg : bool (** Whether the constructor takes an argument *)
  }

(** Kind of type definition *)
type type_kind =
  | Abstract (** Abstract type *)
  | Variant of Ident.constructor_ident constructor_info list (** Algebraic data type *)

(** Information about a type definition *)
type 'id type_info =
  { type_ident : 'id
  ; type_params : Types.type_var list
  ; type_kind : type_kind
  }

module String_map = Map.Make (String)

(** Environment mapping identifiers to type schemes *)
type t =
  { values : Ident.value_ident value_info Ident.Map.t
  ; values_by_name : Ident.value_ident value_info String_map.t
  ; types : Ident.type_ident type_info Ident.Map.t
  ; types_by_name : Ident.type_ident type_info String_map.t
  ; constructors : Ident.constructor_ident constructor_info Ident.Map.t
  ; constructors_by_name : Ident.constructor_ident constructor_info String_map.t
  ; user_bindings : (string * Types.ty) list
      (** User-defined bindings in declaration order, for printing *)
  }

(** Empty environment *)
let empty =
  { values = Ident.Map.empty
  ; values_by_name = String_map.empty
  ; types = Ident.Map.empty
  ; types_by_name = String_map.empty
  ; constructors = Ident.Map.empty
  ; constructors_by_name = String_map.empty
  ; user_bindings = []
  }
;;

(** Add a value binding, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_value (info : string value_info) env =
  let ident = Ident.create_value info.value_ident in
  let resolved = { value_ident = ident; value_scheme = info.value_scheme } in
  let env =
    { env with
      values = Ident.Map.add ident resolved env.values
    ; values_by_name = String_map.add info.value_ident resolved env.values_by_name
    }
  in
  (resolved, env)
;;

(** Update a value binding with an existing identifier. *)
let set_value (info : Ident.value_ident value_info) env =
  { env with
    values = Ident.Map.add info.value_ident info env.values
  ; values_by_name =
      String_map.add (Ident.name info.value_ident) info env.values_by_name
  }
;;

(** Add a type definition, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_type (info : string type_info) env =
  let ident = Ident.create_type info.type_ident in
  let resolved = { type_ident = ident; type_params = info.type_params; type_kind = info.type_kind } in
  let env =
    { env with
      types = Ident.Map.add ident resolved env.types
    ; types_by_name = String_map.add info.type_ident resolved env.types_by_name
    }
  in
  (resolved, env)
;;

(** Update the kind of an existing type definition. *)
let set_type_kind ident kind env =
  match Ident.Map.find_opt ident env.types with
  | None -> failwith "set_type_kind: type not found"
  | Some info ->
    let updated = { info with type_kind = kind } in
    { env with
      types = Ident.Map.add ident updated env.types
    ; types_by_name = String_map.add (Ident.name ident) updated env.types_by_name
    }
;;

(** Add a constructor, creating a fresh identifier. Returns the resolved info and updated env. *)
let add_constructor (info : string constructor_info) env =
  let ident = Ident.create_constructor info.con_ident in
  let resolved =
    { con_ident = ident
    ; con_type_ident = info.con_type_ident
    ; con_scheme = info.con_scheme
    ; con_has_arg = info.con_has_arg
    }
  in
  let env =
    { env with
      constructors = Ident.Map.add ident resolved env.constructors
    ; constructors_by_name =
        String_map.add info.con_ident resolved env.constructors_by_name
    }
  in
  (resolved, env)
;;

(** Record a user-visible binding for display *)
let add_user_binding name ty env =
  { env with user_bindings = env.user_bindings @ [ name, ty ] }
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
    (fun (name, ty) -> Printf.printf "%s : %s\n" name (Print.string_of_ty ty))
    env.user_bindings
;;
