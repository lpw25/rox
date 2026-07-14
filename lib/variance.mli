(** Variance lattice for type-parameter polarity.

    A type parameter's variance describes how subtyping flows through it.
    The five points form the lattice:

    {v
                Invariant
                /       \
          Covariant   Contravariant
              |          /
      Strictly_covariant
                \       /
                Bivariant
    v}

    [Invariant] forbids substitution; [Covariant]/[Contravariant] permit
    substitution in one direction; [Bivariant] permits substitution in
    both (the parameter doesn't appear in the body, like a phantom).

    There are two levels of covariance. [Strictly_covariant] means every
    occurrence is strictly positive: never under an arrow's domain (at
    any depth — a double negation composes to plain [Covariant], not
    back to [Strictly_covariant]) and inside another constructor's
    argument only where that parameter is itself strictly covariant.
    Strict covariance is what the strict-positivity check on recursive
    types (in [Infer_type_decl]) composes through. Surface [++]
    declares [Strictly_covariant]; a plain [+] means [Covariant], so
    annotating a strictly covariant parameter with [+] deliberately
    hides its strictness. *)
type t =
  | Bivariant
  | Strictly_covariant
  | Covariant
  | Contravariant
  | Invariant

(** Least upper bound. Used to combine the variance contributions of
    multiple occurrences of the same parameter. *)
val join : t -> t -> t

(** Variance composition. [compose outer inner] is the variance of a
    parameter that occurs at variance [inner] inside a position whose
    own variance with respect to the parameter is [outer]. The arrow
    rule (flipping argument variance) and the rule for type-application
    arguments (passing the head's declared variance through) both fall
    out of [compose]. *)
val compose : t -> t -> t

(** [allows_declared ~declared ~inferred] is [true] iff a user-declared
    annotation [declared] is consistent with the inferred variance
    [inferred]. The user is allowed to be more restrictive than the
    code requires (declaring [Invariant] always succeeds), but cannot
    claim a variance the body would not support. *)
val allows_declared : declared:t -> inferred:t -> bool

(** Short prefix used in printed type declarations: ["++"] for
    [Strictly_covariant], ["+"] for [Covariant], ["-"] for
    [Contravariant], ["+-"] for [Bivariant], and the empty string for
    [Invariant]. *)
val to_short_string : t -> string

(** Long human-readable name, used in error messages. *)
val to_string : t -> string

(** Convert an [Ast.variance option] (the surface form) into a
    [Variance.t option]. [None] means "no annotation". *)
val of_ast_option : Ast.variance option -> t option
