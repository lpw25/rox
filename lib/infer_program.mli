(** Top-level program type inference *)

(** Infer types for a program (list of declarations) *)
val infer_program : Ast.program -> Type_env.t
