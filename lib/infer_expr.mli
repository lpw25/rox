(** Expression type inference *)

(** Check if an expression is syntactically a function literal (for the
    restriction that recursive bindings must bind a function). *)
val is_fun : Ast.expr -> bool

(** Check if an expression is a syntactic value (for value restriction) *)
val is_value : Ast.expr -> bool

(** Infer the type of a function with multiple parameters *)
val infer_fun : Env.t -> Ast.pattern Ast.located list -> Ast.expr Ast.located -> Types.ty

(** Infer the type of an expression *)
val infer_expr : Env.t -> Ast.expr Ast.located -> Types.ty

(** Unify two types, raising a type error on failure *)
val unify_expr : Env.t -> Ast.location -> Types.ty -> Types.ty -> unit
