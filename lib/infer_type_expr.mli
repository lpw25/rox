(** Convert source type expressions to internal types *)

(** Environment mapping type variable names to types *)
module Ty_var_env : sig
  type t = (string * Types.ty) list
  (* CR: This type should be abstract and an [add] function provided. *)

  val empty : t
end

(** Convert a source type expression to an internal type,
    using a mapping from type variable names to type variables *)
val infer_type_expr : Env.t -> Ty_var_env.t -> Ast.type_expr -> Types.ty

(** Infer a type from a type expression, collecting type variables automatically *)
val infer_type_scheme : Env.t -> Ast.type_expr -> Types.ty
