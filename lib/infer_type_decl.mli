(** Type declaration processing *)

(** Desugar function parameters into nested Fun expressions *)
val desugar_fun_params
  :  Ast.pattern Ast.located list
  -> Ast.expr Ast.located
  -> Ast.expr Ast.located

(** Process a type declaration, returning updated environment *)
val process_type_decl : Env.t -> Ast.type_decl Ast.located -> Env.t
