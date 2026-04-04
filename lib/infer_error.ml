(** Type error reporting for inference *)

exception Type_error of Ast.location * string

(** Raise a type error at a given location *)
let type_error loc msg = raise (Type_error (loc, msg))
