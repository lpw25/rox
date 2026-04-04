(** Type error reporting for inference *)

exception Type_error of Ast.location * string

(** Raise a type error at a given location *)
val type_error : Ast.location -> string -> 'a
