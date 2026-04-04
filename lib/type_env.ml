(* CR: This file needs an mli file. Never make an ml file without an mli file. *)

(** Type environment for managing bindings *)

(* CR: This map should be part of the [Ident] module as [Ident.Map]. It should
   be a proper map built with the standard libraries [Map.Make], rather than an
   association list. *)
(** Module for identifier-keyed maps *)
module Ident_map = struct
  type 'a t = (int * string * 'a) list

  let empty = []
  let add ident value map = (Ident.stamp ident, Ident.name ident, value) :: map

  let find ident map =
    match List.find_opt (fun (s, _, _) -> s = Ident.stamp ident) map with
    | Some (_, _, v) -> v
    | None -> raise Not_found
  ;;

  let find_opt ident map =
    match List.find_opt (fun (s, _, _) -> s = Ident.stamp ident) map with
    | Some (_, _, v) -> Some v
    | None -> None
  ;;
end

(** Information about a type definition *)
type type_info =
  { type_ident : Ident.type_ident
  ; type_params : Types.type_var list
  ; type_kind : type_kind
  }

(** Kind of type definition *)
and type_kind =
  | Abstract (** Abstract type *)
  | Variant of constructor_info list (** Algebraic data type *)

(** Information about a constructor *)
and constructor_info =
  { con_ident : Ident.constructor_ident
  ; con_type_ident : Ident.type_ident (** The type this constructor belongs to *)
  ; con_arg : Types.ty option (** Argument type, if any *)
  ; con_result : Types.ty (** Result type *)
  }

(* CR: The environment should contain type maps for each namespace. One [Ident.t] map
   for looking names up by their identifier and one [string] map for looking things
   up by their name. *)
(** Environment mapping identifiers to type schemes *)
type t =
  { values : Types.scheme Ident_map.t (** Value bindings *)
  ; types : type_info Ident_map.t (** Type definitions *)
  ; constructors : constructor_info Ident_map.t (** Constructor bindings *)
  ; user_bindings : (string * Types.ty) list
      (** User-defined bindings in declaration order, for printing *)
  }

(** Empty environment *)
let empty =
  { values = Ident_map.empty
  ; types = Ident_map.empty
  ; constructors = Ident_map.empty
  ; user_bindings = []
  }
;;

(* CR: Please rename these [extend_foo] functions to [add_foo] because
   that is what I am used to. *)
(** Add a value binding *)
let extend_value ident scheme env =
  { env with values = Ident_map.add ident scheme env.values }
;;

(** Add a type definition *)
let extend_type type_ident params kind env =
  let type_info = { type_ident; type_params = params; type_kind = kind } in
  { env with types = Ident_map.add type_ident type_info env.types }
;;

(** Add a constructor *)
let extend_constructor con_ident type_ident arg result env =
  let con_info =
    { con_ident; con_type_ident = type_ident; con_arg = arg; con_result = result }
  in
  { env with constructors = Ident_map.add con_ident con_info env.constructors }
;;

(** Record a user-visible binding for display *)
let add_user_binding name ty env =
  { env with user_bindings = env.user_bindings @ [ name, ty ] }
;;

(** Lookup a value by identifier *)
let find_value ident env = Ident_map.find ident env.values

(** Lookup a value by identifier (option) *)
let find_value_opt ident env = Ident_map.find_opt ident env.values

(** Lookup a type by identifier *)
let find_type ident env = Ident_map.find ident env.types

(** Lookup a constructor by identifier *)
let find_constructor ident env = Ident_map.find ident env.constructors

(* CR: Rather than have these functions in a submodule, just call them
   [lookup_value], [lookup_type] and [lookup_constructor] *)
(** Lookup by name helpers (for use during name resolution) *)
module Name_lookup = struct
  let find_value name env =
    List.find_map
      (fun (stamp, stored_name, scheme) ->
        if stored_name = name
        then
          Some ({ Ident.name = stored_name; stamp; namespace = Ident.Value_namespace }, scheme)
        else None)
      env.values
  ;;

  let find_type name env =
    List.find_map
      (fun (_stamp, _stored_name, info) ->
        if Ident.name info.type_ident = name then Some (info.type_ident, info) else None)
      env.types
  ;;

  let find_constructor name env =
    List.find_map
      (fun (_stamp, _stored_name, info) ->
        if Ident.name info.con_ident = name then Some (info.con_ident, info) else None)
      env.constructors
  ;;
end

(* CR: Move the creation of the initial environment to its own [Predef] d
   module. *)
(** Create initial environment with built-in types and operations *)
let initial_env =
  let int_id = Ident.create_type "int" in
  let bool_id = Ident.create_type "bool" in
  let unit_id = Ident.create_type "unit" in
  let int_ty = Types.Con int_id in
  let bool_ty = Types.Con bool_id in
  let unit_ty = Types.Con unit_id in
  let env =
    empty
    |> extend_type int_id [] Abstract
    |> extend_type bool_id [] Abstract
    |> extend_type unit_id [] Abstract
  in
  let add_binop name ty env =
    let ident = Ident.create_value name in
    let scheme = { Types.quantified = []; body = ty } in
    extend_value ident scheme env
  in
  let int_binop = Types.Arrow (int_ty, Types.Arrow (int_ty, int_ty)) in
  let int_cmp = Types.Arrow (int_ty, Types.Arrow (int_ty, bool_ty)) in
  let bool_binop = Types.Arrow (bool_ty, Types.Arrow (bool_ty, bool_ty)) in
  let _unit_ty = unit_ty in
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
;;

(** Print user-defined bindings *)
let print_env env =
  List.iter
    (fun (name, ty) -> Printf.printf "%s : %s\n" name (Types.string_of_ty ty))
    env.user_bindings
;;
