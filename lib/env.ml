(** Information about a value binding *)
type 'id value_info =
  { ident : 'id
  ; scheme : Types.scheme
  }

(** Information about a constructor *)
type 'id constructor_info =
  { ident : 'id
  ; args : Types.ty list
  ; result : Types.ty
  }

(** Kind of type definition *)
type type_kind =
  | Abstract
  | Variant of Ident.constructor_ident constructor_info list
  | Alias of Types.ty

(** Information about a type definition *)
type 'id type_info =
  { ident : 'id
  ; params : (Types.univar * Variance.t) list
  ; kind : type_kind
  }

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

module String_map = Map.Make (String)

(** Environment mapping identifiers to type schemes *)
type t =
  { level : Level.t
  ; values : Ident.value_ident value_info Ident.Map.t
  ; values_by_name : Ident.value_ident value_info String_map.t
  ; types : Ident.type_ident type_info Ident.Map.t
  ; types_by_name : Ident.type_ident type_info String_map.t
  ; constructors : Ident.constructor_ident constructor_info Ident.Map.t
  ; constructors_by_name : Ident.constructor_ident constructor_info String_map.t
  ; user_bindings : user_binding list
  }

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

let enter_level env = { env with level = Level.succ env.level }
let fresh_type_var env = Types.fresh_type_var env.level
let fresh_var env = Types.fresh_var env.level
let bound_variable (tvar : Types.type_var) env = Level.(tvar.level <= env.level)
let bound_ident id env = Level.(Ident.scope id <= env.level)

(** Add a value binding, creating a fresh identifier. *)
let add_value (info : string value_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_value ~scope info.ident in
  let resolved = { ident; scheme = info.scheme } in
  let env =
    { env with
      level = scope
    ; values = Ident.Map.add ident resolved env.values
    ; values_by_name = String_map.add info.ident resolved env.values_by_name
    }
  in
  resolved, env
;;

(** Update a value binding with an existing identifier. *)
let set_value (info : Ident.value_ident value_info) env =
  { env with
    values = Ident.Map.add info.ident info env.values
  ; values_by_name = String_map.add (Ident.name info.ident) info env.values_by_name
  }
;;

(** Add a type definition, creating a fresh identifier. *)
let add_type (info : string type_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_type ~scope info.ident in
  let resolved = { ident; params = info.params; kind = info.kind } in
  let env =
    { env with
      level = scope
    ; types = Ident.Map.add ident resolved env.types
    ; types_by_name = String_map.add info.ident resolved env.types_by_name
    }
  in
  resolved, env
;;

(** Update an existing type definition's params and kind. *)
let set_type_kind ident params kind env =
  match Ident.Map.find_opt ident env.types with
  | None -> failwith "set_type_kind: type not found" [@coverage off]
  | Some info ->
    let updated = { info with params; kind } in
    { env with
      types = Ident.Map.add ident updated env.types
    ; types_by_name = String_map.add (Ident.name ident) updated env.types_by_name
    }
;;

(** Update an existing type definition's parameter variances. *)
let set_type_variance ident param_variance env =
  match Ident.Map.find_opt ident env.types with
  | None -> failwith "set_type_variance: type not found" [@coverage off]
  | Some info ->
    let params = List.map2 (fun (uv, _) v -> uv, v) info.params param_variance in
    let updated = { info with params } in
    { env with
      types = Ident.Map.add ident updated env.types
    ; types_by_name = String_map.add (Ident.name ident) updated env.types_by_name
    }
;;

(** Add a constructor, creating a fresh identifier. *)
let add_constructor (info : string constructor_info) env =
  let scope = Level.succ env.level in
  let ident = Ident.create_constructor ~scope info.ident in
  let resolved = { ident; args = info.args; result = info.result } in
  let env =
    { env with
      level = scope
    ; constructors = Ident.Map.add ident resolved env.constructors
    ; constructors_by_name = String_map.add info.ident resolved env.constructors_by_name
    }
  in
  resolved, env
;;

let add_user_value name scheme env =
  { env with user_bindings = env.user_bindings @ [ User_value { name; scheme } ] }
;;

let add_user_constructor (info : _ constructor_info) params env =
  let name = Ident.name info.ident in
  { env with
    user_bindings = env.user_bindings @ [ User_constructor { name; info; params } ]
  }
;;

let add_user_type ~name ~params env =
  { env with user_bindings = env.user_bindings @ [ User_type { name; params } ] }
;;

(** The built-in types and operations, bound once so that the built-in
    idents are fixed and can be recognised even if a user declaration
    shadows their names. *)
let int_ident, bool_ident, unit_ident, initial =
  let add_builtin_type name env =
    let info, env = add_type { ident = name; params = []; kind = Abstract } env in
    info.ident, env
  in
  let int_ident, env = add_builtin_type "int" empty in
  let bool_ident, env = add_builtin_type "bool" env in
  let unit_ident, env = add_builtin_type "unit" env in
  let int_ty = Types.constr int_ident [] in
  let bool_ty = Types.constr bool_ident [] in
  let add_binop name ty env =
    let scheme = Types.mono ty in
    let _info, env = add_value { ident = name; scheme } env in
    env
  in
  let int_binop = Types.Arrow (int_ty, Types.Arrow (int_ty, int_ty)) in
  let int_cmp = Types.Arrow (int_ty, Types.Arrow (int_ty, bool_ty)) in
  let bool_binop = Types.Arrow (bool_ty, Types.Arrow (bool_ty, bool_ty)) in
  let env =
    env
    |> add_binop "+" int_binop
    |> add_binop "-" int_binop
    |> add_binop "*" int_binop
    |> add_binop "/" int_binop
    |> add_binop "=" int_cmp
    |> add_binop "<>" int_cmp
    |> add_binop "<" int_cmp
    |> add_binop "<=" int_cmp
    |> add_binop ">" int_cmp
    |> add_binop ">=" int_cmp
    |> add_binop "&&" bool_binop
    |> add_binop "||" bool_binop
  in
  int_ident, bool_ident, unit_ident, env
;;

let find_value ident env = Ident.Map.find ident env.values
let find_value_opt ident env = Ident.Map.find_opt ident env.values
let find_type ident env = Ident.Map.find ident env.types
let find_constructor ident env = Ident.Map.find ident env.constructors
let lookup_value name env = String_map.find_opt name env.values_by_name
let lookup_type name env = String_map.find_opt name env.types_by_name
let lookup_constructor name env = String_map.find_opt name env.constructors_by_name

let print_env env =
  List.iter
    (fun binding ->
      match binding with
      | User_value { name; scheme } ->
        Printf.printf "%s : %s\n" name (Print.string_of_ty scheme.body)
      | User_constructor { name; info; params } ->
        Printf.printf
          "%s : %s\n"
          name
          (Print.string_of_constructor ~params ~args:info.args ~result:info.result)
      | User_type { name; params } ->
        Printf.printf "type %s\n" (Print.string_of_type_decl ~params ~name))
    env.user_bindings
;;
