(** Lexer for the Rox language *)

exception Lexer_error of string

(** Tokenize the next token from a lexing buffer *)
val token : Lexing.lexbuf -> Parser.token

(** String representation of a token *)
val string_of_token : Parser.token -> string
