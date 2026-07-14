(** Pattern type inference *)

(** Infer the type of a pattern, resolving its binders to fresh stamped
    idents. Returns the typed pattern and the environment extended with
    the pattern's bindings (as monomorphic schemes — generalisation,
    when it applies, is the caller's job). *)
val infer_pattern : Env.t -> Ast.pattern Ast.located -> Typed_ast.pattern * Env.t

(** Walk a typed pattern and return its binders, paired with their
    inferred types. Used by [let]/[val] handling to rebind the pattern's
    idents with polymorphic schemes after generalisation. *)
val pattern_bindings : Typed_ast.pattern -> (Ident.value_ident * Types.ty) list
