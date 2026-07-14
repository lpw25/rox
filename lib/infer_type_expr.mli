(** Convert source type expressions to internal types *)

(** Environment mapping type variable names to types *)
module Ty_var_env : sig
  type t

  val empty : t
  val add : string -> Types.ty -> t -> t
end

(** Convert a source type expression to an internal type,
    using a mapping from type variable names to type variables *)
val infer_type_expr : Env.t -> Ty_var_env.t -> Ast.type_expr -> Types.ty

(** Infer a type from a type expression, collecting type variables automatically *)
val infer_type_scheme : Env.t -> Ast.type_expr -> Types.ty

(** Hook that [Sem_elab] installs to check a refinement body. The default
    rejects refinements as unsupported; [Sem_elab] overrides at startup to
    elaborate and well-formedness-check the body, returning the resulting
    semantic formula for storage in the surrounding [Types.Refine] node.
    Arguments are the environment, the refinement binder name, the
    binder's type, and the formula source. *)
val refinement_body_checker
  : (Env.t -> string -> Types.ty -> Ast.formula Ast.located -> Types.formula) ref
