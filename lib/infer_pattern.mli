(** Pattern type inference *)

(** Infer the type of a pattern, returning the type and new bindings *)
val infer_pattern :
  Type_env.t ->
  Ast.pattern Ast.located ->
  Types.ty * string Type_env.value_info list

(** Instantiate a constructor, returning (fresh_arg option, fresh_result) *)
val instantiate_constructor :
  Ident.constructor_ident Type_env.constructor_info -> Types.ty option * Types.ty

(** Lookup a built-in type by name *)
val lookup_type_by_name : Type_env.t -> string -> Types.ty
