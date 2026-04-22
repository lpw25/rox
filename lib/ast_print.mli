(** Pretty-print surface-level AST nodes back to source syntax.

    This module produces human-readable strings, not guaranteed-verbatim
    round-trips; parentheses are inserted where needed to preserve the
    parsed meaning, but operator spacing and comments are not preserved. *)

val string_of_type_expr : Ast.type_expr -> string
val string_of_pattern : Ast.pattern -> string
val string_of_expr : Ast.expr -> string
val string_of_formula : Ast.formula -> string
val string_of_type_param : Ast.type_param -> string
val string_of_constructor_decl : Ast.constructor_decl -> string
val string_of_type_decl : Ast.type_decl -> string
