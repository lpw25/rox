(** Pretty-print surface-level AST nodes back to source syntax. *)

let paren_if b s = if b then "(" ^ s ^ ")" else s

let string_of_variance = function
  | Ast.Covariant -> "+"
  | Ast.Contravariant -> "-"
;;

let string_of_type_param (tp : Ast.type_param) =
  match tp.variance with
  | None -> tp.name
  | Some v -> string_of_variance v ^ tp.name
;;

let string_of_literal = function
  | Ast.Int n -> string_of_int n
  | Ast.Bool true -> "true"
  | Ast.Bool false -> "false"
  | Ast.Unit -> "()"
;;

(* Precedence levels for types:
   0 = arrow (right-assoc)
   1 = tuple
   2 = application
   3 = atom *)
let rec type_expr_prec p (te : Ast.type_expr) =
  match te with
  | Var name -> name
  | Con (name, []) -> name
  | Con (name, [ arg ]) -> type_expr_prec 3 arg ^ " " ^ name
  | Con (name, args) ->
    "(" ^ String.concat ", " (List.map (type_expr_prec 0) args) ^ ") " ^ name
  | Arrow (None, t1, t2) ->
    paren_if
      (p > 0)
      (type_expr_prec 1 t1 ^ " -> " ^ type_expr_prec 0 t2)
  | Arrow (Some name, t1, t2) ->
    paren_if
      (p > 0)
      ("(" ^ name ^ " : " ^ type_expr_prec 0 t1 ^ ") -> " ^ type_expr_prec 0 t2)
  | Tuple ts ->
    paren_if (p > 1) (String.concat " * " (List.map (type_expr_prec 2) ts))
  | Refine (name, t, f) ->
    "{" ^ name ^ " : " ^ type_expr_prec 0 t ^ " | " ^ formula_prec 0 f.value ^ "}"

(* Pattern grammar is parenthesised enough that precedence-tracking isn't
   needed: constructor applications always wrap their args in parens,
   tuples always wrap, and constraints always wrap. *)
and pattern_prec _ (pat : Ast.pattern) =
  match pat with
  | Var name -> name
  | Any -> "_"
  | Lit l -> string_of_literal l
  | Con (name, []) -> name
  | Con (name, args) ->
    name
    ^ " ("
    ^ String.concat ", " (List.map (fun p -> pattern_prec 1 p.Ast.value) args)
    ^ ")"
  | Tuple ps ->
    "(" ^ String.concat ", " (List.map (fun p -> pattern_prec 1 p.Ast.value) ps) ^ ")"
  | Constraint (p, t) ->
    paren_if true (pattern_prec 1 p.value ^ " : " ^ type_expr_prec 0 t)

(* Precedence levels for expressions:
   0 = top (let/fun/if/match)
   1 = ||
   2 = &&
   3 = comparison (= <> < <= > >=)
   4 = + -
   5 = * /
   6 = unary minus
   7 = application
   8 = atom *)
and expr_prec p (e : Ast.expr) =
  let op_prec = function
    | "||" -> Some 1
    | "&&" -> Some 2
    | "=" | "<>" | "<" | "<=" | ">" | ">=" -> Some 3
    | "+" | "-" -> Some 4
    | "*" | "/" -> Some 5
    | _ -> None
  in
  let as_binop e =
    match e with
    | Ast.App ({ value = App ({ value = Var op; _ }, lhs); _ }, rhs) ->
      (match op_prec op with
       | Some op_p -> Some (op, op_p, lhs, rhs)
       | None -> None)
    | _ -> None
  in
  match as_binop e with
  | Some (op, op_p, lhs, rhs) ->
    paren_if
      (p > op_p)
      (expr_prec op_p lhs.value ^ " " ^ op ^ " " ^ expr_prec (op_p + 1) rhs.value)
  | None -> expr_non_op p e

and expr_non_op p (e : Ast.expr) =
  match e with
  | Var name -> name
  | Lit l -> string_of_literal l
  | App (f, x) ->
    paren_if (p > 7) (expr_prec 7 f.value ^ " " ^ expr_prec 8 x.value)
  | Fun (p1, body) ->
    paren_if
      (p > 0)
      ("fun " ^ pattern_prec 3 p1.value ^ " -> " ^ expr_prec 0 body.value)
  | Let (pat, params, e1, e2) ->
    let params_str =
      match params with
      | [] -> ""
      | ps -> " " ^ String.concat " " (List.map (fun p -> pattern_prec 3 p.Ast.value) ps)
    in
    paren_if
      (p > 0)
      ("let "
       ^ pattern_prec 3 pat.value
       ^ params_str
       ^ " = "
       ^ expr_prec 0 e1.value
       ^ " in "
       ^ expr_prec 0 e2.value)
  | Let_rec (name, params, e1, e2) ->
    let params_str =
      match params with
      | [] -> ""
      | ps -> " " ^ String.concat " " (List.map (fun p -> pattern_prec 3 p.Ast.value) ps)
    in
    paren_if
      (p > 0)
      ("let rec "
       ^ name
       ^ params_str
       ^ " = "
       ^ expr_prec 0 e1.value
       ^ " in "
       ^ expr_prec 0 e2.value)
  | Tuple es ->
    "(" ^ String.concat ", " (List.map (fun e -> expr_prec 0 e.Ast.value) es) ^ ")"
  | Con (name, []) -> name
  | Con (name, args) ->
    name
    ^ " ("
    ^ String.concat ", " (List.map (fun e -> expr_prec 0 e.Ast.value) args)
    ^ ")"
  | If (c, t, f) ->
    paren_if
      (p > 0)
      ("if "
       ^ expr_prec 0 c.value
       ^ " then "
       ^ expr_prec 0 t.value
       ^ " else "
       ^ expr_prec 0 f.value
       ^ " end")
  | Match (scrut, cases) ->
    let case_strs =
      List.map
        (fun (pat, rhs) ->
          "| "
          ^ pattern_prec 1 pat.Ast.value
          ^ " -> "
          ^ expr_prec 0 rhs.Ast.value)
        cases
    in
    paren_if
      (p > 0)
      ("match "
       ^ expr_prec 0 scrut.value
       ^ " with "
       ^ String.concat " " case_strs
       ^ " end")
  | Constraint (e, t) ->
    "(" ^ expr_prec 0 e.value ^ " : " ^ type_expr_prec 0 t ^ ")"

(* Precedence levels for formulas:
   0 = ==> (right-assoc)
   1 = ||  (right-assoc)
   2 = &&  (right-assoc)
   3 = not (prefix)
   4 = eq / atom *)
and formula_prec p (f : Ast.formula) =
  match f with
  | Implies (f1, f2) ->
    paren_if (p > 0) (formula_prec 1 f1.value ^ " ==> " ^ formula_prec 0 f2.value)
  | Or (f1, f2) ->
    paren_if (p > 1) (formula_prec 2 f1.value ^ " || " ^ formula_prec 1 f2.value)
  | And (f1, f2) ->
    paren_if (p > 2) (formula_prec 3 f1.value ^ " && " ^ formula_prec 2 f2.value)
  | Not f -> paren_if (p > 3) ("not " ^ formula_prec 3 f.value)
  | Eq (t1, t2) -> expr_prec 3 t1.value ^ " = " ^ expr_prec 3 t2.value
  | Atom e -> expr_prec 0 e.value
;;

let string_of_type_expr te = type_expr_prec 0 te
let string_of_pattern p = pattern_prec 0 p
let string_of_expr e = expr_prec 0 e
let string_of_formula f = formula_prec 0 f

let string_of_con_component (c : Ast.con_component) =
  match c.name with
  | None ->
    (* Constructor components can be arrows at top level (no parens
       needed) but a top-level tuple would clash with the payload-level
       [*] separator, so parenthesize it defensively. *)
    (match c.ty with
     | Tuple _ -> "(" ^ type_expr_prec 0 c.ty ^ ")"
     | _ -> type_expr_prec 0 c.ty)
  | Some x -> "(" ^ x ^ " : " ^ type_expr_prec 0 c.ty ^ ")"
;;

let string_of_constructor_decl (cd : Ast.constructor_decl) =
  match cd.arg with
  | [] -> cd.name
  | cs -> cd.name ^ " of " ^ String.concat " * " (List.map string_of_con_component cs)
;;

let string_of_type_params = function
  | [] -> ""
  | [ p ] -> string_of_type_param p ^ " "
  | ps -> "(" ^ String.concat ", " (List.map string_of_type_param ps) ^ ") "
;;

let string_of_type_decl (td : Ast.type_decl) =
  let header = string_of_type_params td.params ^ td.name in
  match td.kind with
  | Alias t -> header ^ " == " ^ type_expr_prec 0 t
  | Variant cs ->
    header ^ " = " ^ String.concat " | " (List.map string_of_constructor_decl cs)
;;
