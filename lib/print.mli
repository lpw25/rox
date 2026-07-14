(** Pretty-printing for types *)

(** String representation of a type, assigning fresh names to variables *)
val string_of_ty : Types.ty -> string

(** String representations of two types, sharing variable names across
    them so occurrences of the same variable print with the same name. *)
val string_of_ty_pair : Types.ty -> Types.ty -> string * string

(** String representation of a type scheme with explicit quantification,
    e.g. ['a 'b. 'a -> 'b]. *)
val string_of_scheme : Types.scheme -> string

(** String representation of a constructor's signature. Zero-arg
    constructors render as just their result type; otherwise the args
    are shown as a product [arg1 * ... * argn -> result], with parens
    around any arrow or tuple arg to keep the product structure
    unambiguous. Variable names are assigned starting from [params]. *)
val string_of_constructor
  :  params:Types.univar list
  -> args:Types.ty list
  -> result:Types.ty
  -> string

(** String representation of a type declaration's header (parameters
    with variance prefixes plus the type name). *)
val string_of_type_decl : params:(Types.univar * Variance.t) list -> name:string -> string
