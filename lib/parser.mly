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
let te_arrow name a b : Ast.type_expr = Arrow (name, a, b)
let te_tuple ts : Ast.type_expr = Tuple ts
let te_app args name : Ast.type_expr = Con (name, args)
let te_refine name ty body : Ast.type_expr = Refine (name, ty, body)

let f_atom e : Ast.formula = Atom e
let f_eq e1 e2 : Ast.formula = Eq (e1, e2)
let f_and f1 f2 : Ast.formula = And (f1, f2)
let f_or f1 f2 : Ast.formula = Or (f1, f2)
let f_not f : Ast.formula = Not f
let f_implies f1 f2 : Ast.formula = Implies (f1, f2)

let cc_anon t : Ast.con_component = { name = None; ty = t }
let cc_named n t : Ast.con_component = { name = Some n; ty = t }

let tp_infer n : Ast.type_param = { variance = None; name = n }
let tp_strictly_co n : Ast.type_param = { variance = Some Strictly_covariant; name = n }
let tp_co n : Ast.type_param = { variance = Some Covariant; name = n }
let tp_contra n : Ast.type_param = { variance = Some Contravariant; name = n }
let tp_bi n : Ast.type_param = { variance = Some Bivariant; name = n }

let pat_var s : Ast.pattern = Var s
let pat_any : Ast.pattern = Any
let pat_lit l : Ast.pattern = Lit l
let pat_con n ps : Ast.pattern = Con (n, ps)
let pat_tuple ps : Ast.pattern = Tuple ps
let pat_constraint p t : Ast.pattern = Constraint (p, t)

let e_var s : Ast.expr = Var s
let e_lit l : Ast.expr = Lit l
let e_app f x : Ast.expr = App (f, x)
let e_let p ps e1 e2 : Ast.expr = Let (p, ps, e1, e2)
let e_letrec n ps e1 e2 : Ast.expr = Let_rec (n, ps, e1, e2)
let e_tuple es : Ast.expr = Tuple es
let e_con n es : Ast.expr = Con (n, es)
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
%token LET REC IN FUN MATCH WITH TYPE IF THEN ELSE OF VAL END NOT
%token EQUALEQUAL IMPLIES
%token LPAREN RPAREN LBRACE RBRACE COMMA BAR ARROW EQUAL TIMES COLON
%token PLUS MINUS DIV PLUSMINUS PLUSPLUS
%token LT LE GT GE NEQ
%token AND OR
%token UNDERSCORE
%token EOF

(* Bare UIDENT (0-arg constructor) has lower precedence than LPAREN so
   that [UIDENT LPAREN …] shifts into the [UIDENT (args)] rule rather
   than reducing to a bare constructor followed by a separate atom. *)
%nonassoc below_ATOMIC
%nonassoc LPAREN

(* Precedence for operators. Formula connectives IMPLIES/OR/AND/NOT
   sit below EQUAL; inside a refinement body they are the formula-level
   rules, but in expression context they fall through to [binop_expr]. *)
%right IMPLIES
%right OR
%right AND
%nonassoc NOT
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
  | VAL name = IDENT EQUAL body = expr
    { Val (mk $startpos $endpos
        ((Fun { is_rec = false; name; params = []; body }) : Ast.val_decl)) }
  | VAL name = IDENT params = nonempty_list(atomic_pattern) EQUAL body = expr
    { Val (mk $startpos $endpos
        ((Fun { is_rec = false; name; params; body }) : Ast.val_decl)) }
  | VAL LPAREN p = pattern_inner RPAREN EQUAL body = expr
    { Val (mk $startpos $endpos
        (Bind { pat = mk $startpos($2) $endpos($4) p; body })) }
  | VAL UNDERSCORE EQUAL body = expr
    { Val (mk $startpos $endpos
        (Bind { pat = mk $startpos($2) $endpos($2) pat_any; body })) }
  | VAL REC name = IDENT EQUAL body = expr
    { Val (mk $startpos $endpos
        ((Fun { is_rec = true; name; params = []; body }) : Ast.val_decl)) }
  | VAL REC name = IDENT params = nonempty_list(atomic_pattern) EQUAL body = expr
    { Val (mk $startpos $endpos
        ((Fun { is_rec = true; name; params; body }) : Ast.val_decl)) }

(* Type declarations *)
located_type_decl:
  | td = type_decl_body { mk $startpos $endpos td }

type_decl_body:
  | name = IDENT EQUAL cs = constructor_decls
    { ({ name; params = []; kind = Variant cs } : Ast.type_decl) }
  | p = type_param name = IDENT EQUAL cs = constructor_decls
    { ({ name; params = [p]; kind = Variant cs } : Ast.type_decl) }
  | LPAREN params = separated_nonempty_list(COMMA, type_param) RPAREN
    name = IDENT EQUAL cs = constructor_decls
    { ({ name; params; kind = Variant cs } : Ast.type_decl) }
  | name = IDENT EQUALEQUAL t = type_expr
    { ({ name; params = []; kind = Alias t } : Ast.type_decl) }
  | p = type_param name = IDENT EQUALEQUAL t = type_expr
    { ({ name; params = [p]; kind = Alias t } : Ast.type_decl) }
  | LPAREN params = separated_nonempty_list(COMMA, type_param) RPAREN
    name = IDENT EQUALEQUAL t = type_expr
    { ({ name; params; kind = Alias t } : Ast.type_decl) }

(* Type parameters with optional variance annotations *)
type_param:
  | tv = TVAR          { tp_infer tv }
  | PLUS tv = TVAR     { tp_co tv }
  | MINUS tv = TVAR    { tp_contra tv }
  | PLUSMINUS tv = TVAR { tp_bi tv }
  | PLUSPLUS tv = TVAR { tp_strictly_co tv }

(* Constructor declarations with optional leading BAR *)
constructor_decls:
  | option(BAR) cs = separated_nonempty_list(BAR, constructor_decl)  { cs }

constructor_decl:
  | name = UIDENT
    { ({ name; arg = [] } : Ast.constructor_decl) }
  | name = UIDENT OF arg = constructor_payload
    { ({ name; arg } : Ast.constructor_decl) }

(*
  Constructor payloads.

  [C of τ] is a single-component payload [[{None; τ}]].
  [C of τ₁ * ... * τₙ] is a multi-component payload. Components may
  bind names via [(x : τᵢ)] so later components can refer to [xᵢ]
  (dependent products).
*)
constructor_payload:
  | c = con_component TIMES cs = separated_nonempty_list(TIMES, con_component)
    { c :: cs }
  | c = con_component { [c] }

(*
  A constructor payload component's type is either a single [con_type_app]
  or a (possibly nested) arrow of [con_type_app]s. Tuples are not allowed
  at the top of a component's type because `*` is reserved for payload-
  level product structure — use parens (`(t * u)`) or a declared tuple
  type to embed a tuple inside a component.
*)
con_component:
  | LPAREN x = IDENT COLON t = type_expr RPAREN
    { cc_named x t }
  | t = con_component_type
    { cc_anon t }

con_component_type:
  | t1 = con_type_app ARROW t2 = con_component_type { te_arrow None t1 t2 }
  | t = con_type_app { t }

(*
  Restricted constructor-arg type grammar.
  To avoid the RPAREN ambiguity between parenthesized types and
  multi-param type application, we parse constructor arg types with
  a restricted grammar that doesn't allow bare parenthesized types
  at the type_app level.
*)
con_type_app:
  | t = con_type_atom name = IDENT  { te_app [t] name }
  | t = con_type_atom { t }

con_type_atom:
  | tv = TVAR              { te_var tv }
  | name = IDENT           { te_con name }
  | LPAREN t = type_expr RPAREN { t }
  | LBRACE x = IDENT COLON t = type_expr BAR f = formula RBRACE
    { te_refine x t f }

(* Full type expressions (used inside parenthesized contexts) *)
type_expr:
  | t = type_expr_arrow { t }

type_expr_arrow:
  | t1 = type_expr_tuple ARROW t2 = type_expr_arrow { te_arrow None t1 t2 }
  | LPAREN x = IDENT COLON t1 = type_expr RPAREN ARROW t2 = type_expr_arrow
    { te_arrow (Some x) t1 t2 }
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
  | LBRACE x = IDENT COLON t = type_expr BAR f = formula RBRACE
    { te_refine x t f }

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
  | f = app_expr e = atomic_expr
    { mk $startpos $endpos (e_app f e) }
  | e = atomic_expr { e }

atomic_expr:
  | name = IDENT                   { mk $startpos $endpos (e_var name) }
  | name = UIDENT  %prec below_ATOMIC
    { mk $startpos $endpos (e_con name []) }
  | name = UIDENT LPAREN es = separated_nonempty_list(COMMA, expr) RPAREN
    { mk $startpos $endpos (e_con name es) }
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
  | name = UIDENT  %prec below_ATOMIC
    { mk $startpos $endpos (pat_con name []) }
  | name = UIDENT LPAREN ps = separated_nonempty_list(COMMA, pattern) RPAREN
    { mk $startpos $endpos (pat_con name ps) }
  | LPAREN p = pattern_inner RPAREN
    { mk $startpos $endpos p }

pattern_inner:
  | p = pattern COMMA ps = separated_nonempty_list(COMMA, pattern)
    { pat_tuple (p :: ps) }
  | p = pattern COLON t = type_expr
    { pat_constraint p t }
  | p = pattern { p.Ast.value }

(*
  Formula grammar used inside refinement bodies. Formulas are
  quantifier-free predicates (see docs/refinements.md): atoms (bool-
  typed terms), logical equality [t = t] (polymorphic, distinct from
  the language-level [=] which is int-only), and the connectives
  [&&]/[||]/[not]/[==>].

  [term] is a sub-expression grammar that excludes [&&], [||], [=],
  and [==>] at top level so those tokens are always consumed by the
  enclosing formula rules.
*)
formula:
  | f1 = formula IMPLIES f2 = formula
    { mk $startpos $endpos (f_implies f1 f2) }
  | f1 = formula OR f2 = formula
    { mk $startpos $endpos (f_or f1 f2) }
  | f1 = formula AND f2 = formula
    { mk $startpos $endpos (f_and f1 f2) }
  | NOT f = formula  %prec NOT
    { mk $startpos $endpos (f_not f) }
  | t1 = term EQUAL t2 = term
    { mk $startpos $endpos (f_eq t1 t2) }
  | t = term
    { mk $startpos $endpos (f_atom t) }

term:
  | e1 = term PLUS e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "+" e1 e2 }
  | e1 = term MINUS e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "-" e1 e2 }
  | e1 = term TIMES e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "*" e1 e2 }
  | e1 = term DIV e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "/" e1 e2 }
  | e1 = term NEQ e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "<>" e1 e2 }
  | e1 = term LT e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "<" e1 e2 }
  | e1 = term LE e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) "<=" e1 e2 }
  | e1 = term GT e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) ">" e1 e2 }
  | e1 = term GE e2 = term
    { make_binop $startpos $endpos $startpos($2) $endpos($2) ">=" e1 e2 }
  | MINUS e = app_expr
    { make_binop $startpos $endpos $startpos($1) $endpos($1) "-"
        (mk $startpos($1) $startpos($1) (e_lit (Int 0))) e }
  | e = app_expr { e }
