(** Type declaration processing *)

(** Desugar function parameters into nested Fun expressions *)
val desugar_fun_params :
  Ast.pattern Ast.located list -> Ast.expr Ast.located -> Ast.expr Ast.located

(** Process a type declaration, returning updated environment *)
val process_type_decl : Type_env.t -> Ast.type_decl Ast.located -> Type_env.t
