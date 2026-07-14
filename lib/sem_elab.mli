(** Translate the typed AST ([Typed_ast]) into the semantic form
    ([Types.expr]/[Types.formula]).

    Purely structural: all inference happened in [Infer_expr]/
    [Infer_pattern], so no environment, unification, or error paths
    appear here. Surface-only forms are elaborated away — [Constraint]
    nodes are dropped and the [Let]/[Let_rec] parameter sugar is
    desugared into nested [Fun]s. *)

(** Translate a typed pattern. *)
val elaborate_pattern : Typed_ast.pattern -> Types.pattern

(** Translate a typed expression. *)
val elaborate_expr : Typed_ast.expr -> Types.expr

(** Translate a typed formula. *)
val elaborate_formula : Typed_ast.formula -> Types.formula

(** Check a refinement body [{v : τ | φ}] for well-formedness: extend
    [env] with [v : τ], type-check [φ] (atoms at [bool]), and translate
    it to the semantic form for storage in the surrounding
    [Types.Refine] node. Installed into
    [Infer_type_expr.refinement_body_checker] at module load time. *)
val check_refinement
  :  Env.t
  -> string
  -> Types.ty
  -> Ast.formula Ast.located
  -> Types.formula
