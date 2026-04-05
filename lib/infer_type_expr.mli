(** Convert source type expressions to internal types *)

(** Collect free type variables from a type expression, creating fresh
    unification variables for each unique type variable name. *)
val collect_tvars_from_type_expr : Env.t -> Ast.type_expr -> (string * Types.ty) list
(* CR: Rather than exporting this function, export the composition of
   this function and the next one as [infer_type_scheme]. *)

(** Convert a source type expression to an internal type,
    using a mapping from type variable names to type variables *)
val type_expr_to_ty : Env.t -> (string * Types.ty) list -> Ast.type_expr -> Types.ty
(* CR: Rename this to [infer_type_expr]. Make a [Ty_var_env] submodule
   of this module with a type [t] that should be used as the type for
   the second argument to this function. *)
