(** Type declaration processing *)

(** Process a type declaration, returning updated environment *)
val process_type_decl : Env.t -> Ast.type_decl Ast.located -> Env.t
