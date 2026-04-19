(** Pattern exhaustiveness checking (Maranget's usefulness algorithm,
    specialised to the exhaustiveness question only). *)

(** [check env loc ty patterns] verifies that every value of type [ty] is
    matched by at least one of [patterns]. Raises an [Infer_error.type_error]
    at [loc] with an example unmatched value if coverage is incomplete. *)
val check : Env.t -> Ast.location -> Types.ty -> Ast.pattern Ast.located list -> unit
