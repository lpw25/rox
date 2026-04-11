(** Type error reporting for inference *)

exception Type_error of Ast.location * string

(** Create a type error exception value *)
val type_error : Ast.location -> string -> exn
