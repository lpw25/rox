(** Pretty-printing for types *)

(** String representation of a type, assigning fresh names to variables *)
val string_of_ty : Types.ty -> string

(** String representations of two types, sharing variable names across
    them so occurrences of the same variable print with the same name. *)
val string_of_ty_pair : Types.ty -> Types.ty -> string * string

(** String representation of a type scheme with explicit quantification,
    e.g. ['a 'b. 'a -> 'b]. *)
val string_of_scheme : Types.scheme -> string
