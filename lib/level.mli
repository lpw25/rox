(** Type variable levels for let-polymorphism and scope tracking. *)

type t [@@deriving sexp, compare]

(** The outermost level. *)
val zero : t

(** The next deeper level. *)
val succ : t -> t

(** Test whether one level is at or outside another. [l1 <= l2] means
    [l1] is at the same depth as or shallower than [l2]. *)
val ( <= ) : t -> t -> bool

(** Strict comparison: [l1 > l2] means [l1] is strictly deeper. *)
val ( > ) : t -> t -> bool
