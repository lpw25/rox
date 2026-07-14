(** Variance lattice for type-parameter polarity. See [variance.mli]
    for the design notes. *)

type t =
  | Bivariant
  | Strictly_covariant
  | Covariant
  | Contravariant
  | Invariant

let join a b =
  match a, b with
  | Bivariant, x | x, Bivariant -> x
  | Invariant, _ | _, Invariant -> Invariant
  | Strictly_covariant, Strictly_covariant -> Strictly_covariant
  | (Strictly_covariant | Covariant), (Strictly_covariant | Covariant) -> Covariant
  | Contravariant, Contravariant -> Contravariant
  | (Strictly_covariant | Covariant), Contravariant
  | Contravariant, (Strictly_covariant | Covariant) -> Invariant
;;

let compose outer inner =
  match outer, inner with
  | Bivariant, _ | _, Bivariant -> Bivariant
  | Invariant, _ | _, Invariant -> Invariant
  | Strictly_covariant, x -> x
  | x, Strictly_covariant -> x
  | Covariant, Covariant -> Covariant
  | Covariant, Contravariant -> Contravariant
  | Contravariant, Covariant -> Contravariant
  | Contravariant, Contravariant -> Covariant
;;

let allows_declared ~declared ~inferred =
  match declared, inferred with
  | _, Bivariant -> true
  | Invariant, _ -> true
  | Strictly_covariant, Strictly_covariant -> true
  | Covariant, (Strictly_covariant | Covariant) -> true
  | Contravariant, Contravariant -> true
  | (Bivariant | Strictly_covariant | Covariant | Contravariant), _ -> false
;;

let to_short_string = function
  | Bivariant -> "+-"
  | Strictly_covariant -> "++"
  | Covariant -> "+"
  | Contravariant -> "-"
  | Invariant -> ""
;;

let to_string = function
  | Bivariant -> "bivariant"
  | Strictly_covariant -> "strictly covariant"
  | Covariant -> "covariant"
  | Contravariant -> "contravariant"
  | Invariant -> "invariant"
;;

let of_ast_option = function
  | None -> None
  | Some Ast.Strictly_covariant -> Some Strictly_covariant
  | Some Ast.Covariant -> Some Covariant
  | Some Ast.Contravariant -> Some Contravariant
  | Some Ast.Bivariant -> Some Bivariant
;;
