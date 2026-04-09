(** Pattern type inference *)

(** Infer the type of a pattern, returning the type and new bindings
    as (name, type) pairs. *)
val infer_pattern
  :  Env.t
  -> Ast.pattern Ast.located
  -> Types.ty * (string * Types.ty) list

(** Lookup a built-in type by name *)
val lookup_type_by_name : Env.t -> string -> Types.ty
