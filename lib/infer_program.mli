(** Top-level program type inference *)

(** Infer types for a program (list of declarations). Resets the internal
    counters and starts from the predefined initial environment. *)
val infer_program : Ast.program -> Env.t

(** Extend an environment with the given program declarations. *)
val extend_env : Env.t -> Ast.program -> Env.t

(** Extend an environment with top-level declarations parsed from a
    source string. Useful in tests to build environments using ordinary
    Rox syntax. *)
val extend_env_from_string : Env.t -> string -> Env.t
