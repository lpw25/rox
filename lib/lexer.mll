{
(** Lexer for the Rox language *)

open Parser

exception Lexer_error of string

let string_of_token = function
  | Parser.IDENT s -> Printf.sprintf "IDENT(%s)" s
  | Parser.UIDENT s -> Printf.sprintf "UIDENT(%s)" s
  | Parser.TVAR s -> Printf.sprintf "TVAR(%s)" s
  | Parser.INT n -> Printf.sprintf "INT(%d)" n
  | Parser.TRUE -> "TRUE"
  | Parser.FALSE -> "FALSE"
  | Parser.LET -> "LET"
  | Parser.REC -> "REC"
  | Parser.IN -> "IN"
  | Parser.FUN -> "FUN"
  | Parser.MATCH -> "MATCH"
  | Parser.WITH -> "WITH"
  | Parser.TYPE -> "TYPE"
  | Parser.IF -> "IF"
  | Parser.THEN -> "THEN"
  | Parser.ELSE -> "ELSE"
  | Parser.OF -> "OF"
  | Parser.LPAREN -> "LPAREN"
  | Parser.RPAREN -> "RPAREN"
  | Parser.LBRACE -> "LBRACE"
  | Parser.RBRACE -> "RBRACE"
  | Parser.COMMA -> "COMMA"
  | Parser.BAR -> "BAR"
  | Parser.ARROW -> "ARROW"
  | Parser.EQUAL -> "EQUAL"
  | Parser.TIMES -> "TIMES"
  | Parser.PLUS -> "PLUS"
  | Parser.MINUS -> "MINUS"
  | Parser.PLUSMINUS -> "PLUSMINUS"
  | Parser.PLUSPLUS -> "PLUSPLUS"
  | Parser.DIV -> "DIV"
  | Parser.LT -> "LT"
  | Parser.LE -> "LE"
  | Parser.GT -> "GT"
  | Parser.GE -> "GE"
  | Parser.NEQ -> "NEQ"
  | Parser.AND -> "AND"
  | Parser.OR -> "OR"
  | Parser.UNDERSCORE -> "UNDERSCORE"
  | Parser.VAL -> "VAL"
  | Parser.END -> "END"

  | Parser.COLON -> "COLON"
  | Parser.EQUALEQUAL -> "EQUALEQUAL"
  | Parser.IMPLIES -> "IMPLIES"
  | Parser.NOT -> "NOT"
  | Parser.EOF -> "EOF"

let keyword_or_ident s =
  match s with
  | "let" -> LET
  | "rec" -> REC
  | "in" -> IN
  | "fun" -> FUN
  | "match" -> MATCH
  | "with" -> WITH
  | "type" -> TYPE
  | "if" -> IF
  | "then" -> THEN
  | "else" -> ELSE
  | "of" -> OF
  | "val" -> VAL
  | "end" -> END
  | "not" -> NOT
  | "true" -> TRUE
  | "false" -> FALSE
  | _ -> IDENT s

[@@@coverage off]
}

let whitespace = [' ' '\t' '\r']
let newline = '\n'
let digit = ['0'-'9']
let lower = ['a'-'z']
let upper = ['A'-'Z']
let ident_char = ['a'-'z' 'A'-'Z' '0'-'9' '_' '\'']

rule token = parse
  | whitespace+        { token lexbuf }
  | newline            { Lexing.new_line lexbuf; token lexbuf }
  | "(*"               { comment 1 lexbuf }
  | digit+ as n        { INT (int_of_string n) }
  | '\'' (lower ident_char* as s) { TVAR ("'" ^ s) }
  | "->"               { ARROW }
  | "==>"              { IMPLIES }
  | "=="               { EQUALEQUAL }
  | "&&"               { AND }
  | "||"               { OR }
  | "<>"               { NEQ }
  | "<="               { LE }
  | ">="               { GE }
  | "+-"               { PLUSMINUS }
  | "-+"               { PLUSMINUS }
  | "++"               { PLUSPLUS }

  | '+'                { PLUS }
  | '-'                { MINUS }
  | '*'                { TIMES }
  | '/'                { DIV }
  | '='                { EQUAL }
  | '<'                { LT }
  | '>'                { GT }
  | '('                { LPAREN }
  | ')'                { RPAREN }
  | '{'                { LBRACE }
  | '}'                { RBRACE }
  | ','                { COMMA }
  | '|'                { BAR }
  | ':'                { COLON }
  | '_' ident_char+ as s  { IDENT s }
  | '_'                { UNDERSCORE }
  | (lower ident_char*) as s
    { keyword_or_ident s }
  | (upper ident_char*) as s  { UIDENT s }
  | eof                { EOF }
  | _ as c             { raise (Lexer_error (Printf.sprintf "Unexpected character: '%c'" c)) }

and comment depth = parse
  | "(*"     { comment (depth + 1) lexbuf }
  | "*)"     { if depth = 1 then token lexbuf else comment (depth - 1) lexbuf }
  | newline  { Lexing.new_line lexbuf; comment depth lexbuf }
  | eof      { raise (Lexer_error "Unterminated comment") }
  | _        { comment depth lexbuf }
