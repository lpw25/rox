(** Type error reporting for inference *)

exception Type_error of Ast.location * string

(** Create a type error exception value *)
let type_error loc msg = Type_error (loc, msg)
