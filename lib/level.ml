(** Type variable levels for let-polymorphism and scope tracking. *)

[@@@coverage off]

type t = int [@@deriving sexp, compare]

[@@@coverage on]

let zero = 0
let succ t = t + 1
let ( <= ) : t -> t -> bool = Stdlib.( <= )
let ( > ) : t -> t -> bool = Stdlib.( > )
