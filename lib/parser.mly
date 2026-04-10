%{
open Ast

let make_loc startpos endpos =
  { line_start = startpos.Lexing.pos_lnum
  ; col_start = startpos.Lexing.pos_cnum - startpos.Lexing.pos_bol
  ; line_end = endpos.Lexing.pos_lnum
  ; col_end = endpos.Lexing.pos_cnum - endpos.Lexing.pos_bol
  ; filename = startpos.Lexing.pos_fname
  }

let mk startpos endpos v =
  { value = v; loc = make_loc startpos endpos }

let rec make_fun pats body =
  match pats with
  | [] -> body
  | p :: ps ->
    let inner = make_fun ps body in
    { value = (Fun (p, inner) : Ast.expr)
    ; loc = { p.loc with col_end = inner.loc.col_end
                        ; line_end = inner.loc.line_end }
    }

(* Helpers to disambiguate constructors shared across types *)
let te_var s : Ast.type_expr = Var s
let te_con s : Ast.type_expr = Con (s, [])
let te_arrow a b : Ast.type_expr = Arrow (a, b)
let te_tuple ts : Ast.type_expr = Tuple ts
let te_app args name : Ast.type_expr = Con (name, args)

let pat_var s : Ast.pattern = Var s
let pat_any : Ast.pattern = Any
let pat_lit l : Ast.pattern = Lit l
let pat_con n p : Ast.pattern = Con (n, p)
let pat_tuple ps : Ast.pattern = Tuple ps
let pat_constraint p t : Ast.pattern = Constraint (p, t)

let e_var s : Ast.expr = Var s
let e_lit l : Ast.expr = Lit l
let e_app f x : Ast.expr = App (f, x)
let e_let p ps e1 e2 : Ast.expr = Let (p, ps, e1, e2)
let e_letrec n ps e1 e2 : Ast.expr = Let_rec (n, ps, e1, e2)
let e_tuple es : Ast.expr = Tuple es
let e_con n e : Ast.expr = Con (n, e)
let e_if c t f : Ast.expr = If (c, t, f)
let e_match e cs : Ast.expr = Match (e, cs)
let e_constraint e t : Ast.expr = Constraint (e, t)
let make_binop startpos endpos op_startpos op_endpos op_name e1 e2 =
  let op = mk op_startpos op_endpos (e_var op_name) in
  let partial = mk startpos op_endpos (e_app op e1) in
  mk startpos endpos (e_app partial e2)

[@@@coverage off]
%}

%token <string> IDENT
%token <string> UIDENT
%token <string> TVAR
%token <int> INT
%token TRUE FALSE
%token LET REC IN FUN MATCH WITH TYPE IF THEN ELSE OF VAL END
%token EQUALEQUAL
%token LPAREN RPAREN COMMA BAR ARROW EQUAL TIMES COLON
%token PLUS MINUS DIV
%token LT LE GT GE NEQ
%token AND OR
%token UNDERSCORE
%token EOF

(* Bare UIDENT (constructor without argument) has lower precedence than
   tokens that can start an atomic_expr, so that UIDENT followed by an
   atomic_expr is parsed as constructor application rather than as a
   bare constructor followed by function application. *)
%nonassoc below_ATOMIC
%nonassoc IDENT UIDENT INT TRUE FALSE LPAREN

(* Precedence for operators *)
%right OR
%right AND
%nonassoc EQUAL NEQ LT LE GT GE
%left PLUS MINUS
%left TIMES DIV


%start <Ast.program> program

%%

(*
  A program is a sequence of declarations.
  All declarations start with a keyword (type, val) so there is no
  ambiguity at declaration boundaries.
*)
program:
  | ds = list(declaration) EOF { ds }

declaration:
  | TYPE td = located_type_decl
    { Type td }
  | VAL name = IDENT EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_fun
          { val_rec = false; val_name = name; val_params = []; val_body = e })) }
  | VAL name = IDENT ps = nonempty_list(atomic_pattern) EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_fun
          { val_rec = false; val_name = name; val_params = ps; val_body = e })) }
  | VAL LPAREN p = pattern_inner RPAREN EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_bind
          { val_pat = mk $startpos($2) $endpos($4) p
          ; val_body = e })) }
  | VAL UNDERSCORE EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_bind
          { val_pat = mk $startpos($2) $endpos($2) pat_any
          ; val_body = e })) }
  | VAL REC name = IDENT EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_fun
          { val_rec = true; val_name = name; val_params = []; val_body = e })) }
  | VAL REC name = IDENT ps = nonempty_list(atomic_pattern) EQUAL e = expr
    { Val (mk $startpos $endpos
        (Val_fun
          { val_rec = true; val_name = name; val_params = ps; val_body = e })) }

(* Type declarations *)
located_type_decl:
  | td = type_decl_body { mk $startpos $endpos td }

type_decl_body:
  | name = IDENT EQUAL cs = constructor_decls
    { { type_name = name; type_params = []; type_kind = Variant cs } }
  | tv = TVAR name = IDENT EQUAL cs = constructor_decls
    { { type_name = name; type_params = [tv]; type_kind = Variant cs } }
  | LPAREN tvs = separated_nonempty_list(COMMA, TVAR) RPAREN
    name = IDENT EQUAL cs = constructor_decls
    { { type_name = name; type_params = tvs; type_kind = Variant cs } }
  | name = IDENT EQUALEQUAL t = type_expr
    { { type_name = name; type_params = []; type_kind = Alias t } }
  | tv = TVAR name = IDENT EQUALEQUAL t = type_expr
    { { type_name = name; type_params = [tv]; type_kind = Alias t } }
  | LPAREN tvs = separated_nonempty_list(COMMA, TVAR) RPAREN
    name = IDENT EQUALEQUAL t = type_expr
    { { type_name = name; type_params = tvs; type_kind = Alias t } }

(* Constructor declarations with optional leading BAR *)
constructor_decls:
  | option(BAR) cs = separated_nonempty_list(BAR, constructor_decl)  { cs }

constructor_decl:
  | name = UIDENT
    { { con_name = name; con_arg = None } }
  | name = UIDENT OF t = constructor_arg_type
    { { con_name = name; con_arg = Some t } }

(*
  Constructor argument types.
  To avoid the RPAREN ambiguity between parenthesized types and
  multi-param type application, we parse constructor arg types with
  a restricted grammar that doesn't allow bare parenthesized types
  at the type_app level.
*)
constructor_arg_type:
  | t = con_type_arrow { t }

con_type_arrow:
  | t1 = con_type_tuple ARROW t2 = con_type_arrow { te_arrow t1 t2 }
  | t = con_type_tuple { t }

con_type_tuple:
  | t = con_type_app TIMES ts = separated_nonempty_list(TIMES, con_type_app)
    { te_tuple (t :: ts) }
  | t = con_type_app { t }

con_type_app:
  | t = con_type_atom name = IDENT  { te_app [t] name }
  | t = con_type_atom { t }

con_type_atom:
  | tv = TVAR              { te_var tv }
  | name = IDENT           { te_con name }
  | LPAREN t = type_expr RPAREN { t }

(* Full type expressions (used inside parenthesized contexts) *)
type_expr:
  | t = type_expr_arrow { t }

type_expr_arrow:
  | t1 = type_expr_tuple ARROW t2 = type_expr_arrow { te_arrow t1 t2 }
  | t = type_expr_tuple { t }

type_expr_tuple:
  | t = type_expr_app TIMES ts = separated_nonempty_list(TIMES, type_expr_app)
    { te_tuple (t :: ts) }
  | t = type_expr_app { t }

type_expr_app:
  | t = type_expr_atom name = IDENT  { te_app [t] name }
  | LPAREN t1 = type_expr COMMA ts = separated_nonempty_list(COMMA, type_expr) RPAREN name = IDENT
    { te_app (t1 :: ts) name }
  | t = type_expr_atom { t }

type_expr_atom:
  | tv = TVAR              { te_var tv }
  | name = IDENT           { te_con name }
  | LPAREN t = type_expr RPAREN { t }

(* Expressions *)
expr:
  | LET p = pattern EQUAL e1 = expr IN e2 = expr
    { mk $startpos $endpos (e_let p [] e1 e2) }
  | LET name = IDENT ps = nonempty_list(atomic_pattern) EQUAL e1 = expr IN e2 = expr
    { mk $startpos $endpos (e_let (mk $startpos(name) $endpos(name) (pat_var name)) ps e1 e2) }
  | LET REC name = IDENT EQUAL e1 = expr IN e2 = expr
    { mk $startpos $endpos (e_letrec name [] e1 e2) }
  | LET REC name = IDENT ps = nonempty_list(atomic_pattern) EQUAL e1 = expr IN e2 = expr
    { mk $startpos $endpos (e_letrec name ps e1 e2) }
  | FUN ps = nonempty_list(atomic_pattern) ARROW e = expr
    { make_fun ps e }
  | IF c = expr THEN t = expr ELSE f = expr END
    { mk $startpos $endpos (e_if c t f) }
  | MATCH e = expr WITH option(BAR) cs = separated_nonempty_list(BAR, match_case) END
    { mk $startpos $endpos (e_match e cs) }
  | e = binop_expr { e }

match_case:
  | p = pattern ARROW e = expr { (p, e) }

binop_expr:
  | e1 = binop_expr PLUS e2 = binop_expr    { make_binop $startpos $endpos $startpos($2) $endpos($2) "+" e1 e2 }
  | e1 = binop_expr MINUS e2 = binop_expr   { make_binop $startpos $endpos $startpos($2) $endpos($2) "-" e1 e2 }
  | e1 = binop_expr TIMES e2 = binop_expr   { make_binop $startpos $endpos $startpos($2) $endpos($2) "*" e1 e2 }
  | e1 = binop_expr DIV e2 = binop_expr     { make_binop $startpos $endpos $startpos($2) $endpos($2) "/" e1 e2 }
  | e1 = binop_expr EQUAL e2 = binop_expr   { make_binop $startpos $endpos $startpos($2) $endpos($2) "=" e1 e2 }
  | e1 = binop_expr NEQ e2 = binop_expr     { make_binop $startpos $endpos $startpos($2) $endpos($2) "<>" e1 e2 }
  | e1 = binop_expr LT e2 = binop_expr      { make_binop $startpos $endpos $startpos($2) $endpos($2) "<" e1 e2 }
  | e1 = binop_expr LE e2 = binop_expr      { make_binop $startpos $endpos $startpos($2) $endpos($2) "<=" e1 e2 }
  | e1 = binop_expr GT e2 = binop_expr      { make_binop $startpos $endpos $startpos($2) $endpos($2) ">" e1 e2 }
  | e1 = binop_expr GE e2 = binop_expr      { make_binop $startpos $endpos $startpos($2) $endpos($2) ">=" e1 e2 }
  | e1 = binop_expr AND e2 = binop_expr     { make_binop $startpos $endpos $startpos($2) $endpos($2) "&&" e1 e2 }
  | e1 = binop_expr OR e2 = binop_expr      { make_binop $startpos $endpos $startpos($2) $endpos($2) "||" e1 e2 }
  | MINUS e = app_expr
    { make_binop $startpos $endpos $startpos($1) $endpos($1) "-" (mk $startpos($1) $startpos($1) (e_lit (Int 0))) e }
  | e = app_expr                              { e }

app_expr:
  | name = UIDENT e = atomic_expr
    { mk $startpos $endpos (e_con name (Some e)) }
  | f = app_expr e = atomic_expr
    { mk $startpos $endpos (e_app f e) }
  | e = atomic_expr { e }

atomic_expr:
  | name = IDENT                   { mk $startpos $endpos (e_var name) }
  | name = UIDENT  %prec below_ATOMIC
    { mk $startpos $endpos (e_con name None) }
  | n = INT                        { mk $startpos $endpos (e_lit (Int n)) }
  | TRUE                           { mk $startpos $endpos (e_lit (Bool true)) }
  | FALSE                          { mk $startpos $endpos (e_lit (Bool false)) }
  | LPAREN RPAREN                  { mk $startpos $endpos (e_lit Unit) }
  | LPAREN e = expr RPAREN         { mk $startpos $endpos e.Ast.value }
  | LPAREN e = expr COLON t = type_expr RPAREN
    { mk $startpos $endpos (e_constraint e t) }
  | LPAREN e = expr COMMA es = separated_nonempty_list(COMMA, expr) RPAREN
    { mk $startpos $endpos (e_tuple (e :: es)) }

(* Patterns *)
pattern:
  | name = UIDENT p = atomic_pattern
    { mk $startpos $endpos (pat_con name (Some p)) }
  | p = atomic_pattern { p }

atomic_pattern:
  | name = IDENT
    { mk $startpos $endpos (pat_var name) }
  | UNDERSCORE
    { mk $startpos $endpos pat_any }
  | n = INT
    { mk $startpos $endpos (pat_lit (Int n)) }
  | TRUE
    { mk $startpos $endpos (pat_lit (Bool true)) }
  | FALSE
    { mk $startpos $endpos (pat_lit (Bool false)) }
  | LPAREN RPAREN
    { mk $startpos $endpos (pat_lit Unit) }
  | name = UIDENT
    { mk $startpos $endpos (pat_con name None) }
  | LPAREN p = pattern_inner RPAREN
    { mk $startpos $endpos p }

pattern_inner:
  | p = pattern COMMA ps = separated_nonempty_list(COMMA, pattern)
    { pat_tuple (p :: ps) }
  | p = pattern COLON t = type_expr
    { pat_constraint p t }
  | p = pattern { p.Ast.value }
