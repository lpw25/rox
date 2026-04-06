(** Expression type inference *)

(** Check if an expression is a syntactic value (for value restriction) *)
val is_value : Ast.expr -> bool

(** Infer the type of a function with multiple parameters *)
val infer_fun : Env.t -> Ast.pattern Ast.located list -> Ast.expr Ast.located -> Types.ty

(** Infer the type of an expression *)
val infer_expr : Env.t -> Ast.expr Ast.located -> Types.ty

(** Unify two types, raising a type error on failure *)
val unify_expr : Env.t -> Ast.location -> Types.ty -> Types.ty -> unit

(** Lookup the type of a binding by name *)
val lookup_binding_ty : string -> string Env.value_info list -> Types.ty -> Types.ty
