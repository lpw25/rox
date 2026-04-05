(** Pattern type inference *)

(** Infer the type of a pattern, returning the type and new bindings *)
val infer_pattern
  :  Env.t
  -> Ast.pattern Ast.located
  -> Types.ty * string Env.value_info list

(** Instantiate a constructor, returning (fresh_arg option, fresh_result) *)
val instantiate_constructor
  :  Env.t
  -> Ident.constructor_ident Env.constructor_info
  -> Types.ty option * Types.ty

(** Lookup a built-in type by name *)
val lookup_type_by_name : Env.t -> string -> Types.ty
