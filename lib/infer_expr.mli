(** Expression type inference. Produces the type-annotated syntax tree
    ([Typed_ast]); [Sem_elab] later translates that into the semantic
    form without re-checking anything. *)

(** Check if an expression is syntactically a function literal (for the
    restriction that recursive bindings must bind a function). *)
val is_fun : Ast.expr -> bool

(** Check if an expression is a syntactic value (for value restriction) *)
val is_value : Ast.expr -> bool

(** Infer a parameter list and body, as in the [fun]/[let f x y = e]
    sugar. Returns the typed parameters, the typed body, and the
    resulting function type (arrows over the parameter types). *)
val infer_fun
  :  Env.t
  -> Ast.pattern Ast.located list
  -> Ast.expr Ast.located
  -> Typed_ast.pattern list * Typed_ast.expr * Types.ty

(** Infer the type of an expression *)
val infer_expr : Env.t -> Ast.expr Ast.located -> Typed_ast.expr

(** Infer a refinement-predicate formula. Atoms are required to have
    type [bool]; the two sides of [Eq] must unify. *)
val infer_formula : Env.t -> Ast.formula Ast.located -> Typed_ast.formula

(** Unify two types, raising a type error on failure *)
val unify_expr : Env.t -> Ast.location -> Types.ty -> Types.ty -> unit
