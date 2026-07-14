(** Translate the typed AST ([Typed_ast]) into the semantic form
    ([Types.expr]/[Types.formula]).

    Purely structural: all inference happened in [Infer_expr]/
    [Infer_pattern], so no environment, unification, or error paths
    appear here. Surface-only forms are elaborated away — [Constraint]
    nodes are dropped and the [Let]/[Let_rec] parameter sugar is
    desugared into nested [Fun]s. *)

(** Convert a surface literal to its semantic counterpart. *)
let literal (l : Ast.literal) : Types.literal =
  match l with
  | Int n -> Int n
  | Bool b -> Bool b
  | Unit -> Unit
;;

let rec elaborate_pattern (pat : Typed_ast.pattern) : Types.pattern =
  let pat_ty = pat.pat_ty in
  match pat.pat_desc with
  | Var ident -> { pat_desc = Var ident; pat_ty }
  | Any -> { pat_desc = Any; pat_ty }
  | Lit l -> { pat_desc = Lit (literal l); pat_ty }
  | Con (ident, args) ->
    { pat_desc = Con (ident, List.map elaborate_pattern args); pat_ty }
  | Tuple pats -> { pat_desc = Tuple (List.map elaborate_pattern pats); pat_ty }
  | Constraint (p, _) -> elaborate_pattern p
;;

let rec elaborate_expr (expr : Typed_ast.expr) : Types.expr =
  let ty = expr.ty in
  match expr.desc with
  | Var ident -> { desc = Var ident; ty }
  | Lit l -> { desc = Lit (literal l); ty }
  | App (func, arg) -> { desc = App (elaborate_expr func, elaborate_expr arg); ty }
  | Fun (pat, body) -> { desc = Fun (elaborate_pattern pat, elaborate_expr body); ty }
  | Let (pat, params, def, body) ->
    let def = elaborate_fun params def in
    { desc = Let (elaborate_pattern pat, def, elaborate_expr body); ty }
  | Let_rec (ident, params, def, body) ->
    let def = elaborate_fun params def in
    { desc = Let_rec (ident, def, elaborate_expr body); ty }
  | Tuple es -> { desc = Tuple (List.map elaborate_expr es); ty }
  | Con (ident, args) -> { desc = Con (ident, List.map elaborate_expr args); ty }
  | If (cond, then_e, else_e) ->
    { desc = If (elaborate_expr cond, elaborate_expr then_e, elaborate_expr else_e); ty }
  | Match (scrutinee, cases) ->
    let cases =
      List.map (fun (pat, body) -> elaborate_pattern pat, elaborate_expr body) cases
    in
    { desc = Match (elaborate_expr scrutinee, cases); ty }
  | Constraint (e, _) -> elaborate_expr e

(** Desugar a parameter list into nested [Fun]s around the body. *)
and elaborate_fun params body : Types.expr =
  match params with
  | [] -> elaborate_expr body
  | pat :: rest ->
    let pat = elaborate_pattern pat in
    let body = elaborate_fun rest body in
    { desc = Fun (pat, body); ty = Types.Arrow (pat.pat_ty, body.ty) }
;;

let rec elaborate_formula (f : Typed_ast.formula) : Types.formula =
  match f with
  | Atom e -> Atom (elaborate_expr e)
  | Eq (l, r) -> Eq (elaborate_expr l, elaborate_expr r)
  | And (f1, f2) -> And (elaborate_formula f1, elaborate_formula f2)
  | Or (f1, f2) -> Or (elaborate_formula f1, elaborate_formula f2)
  | Not f -> Not (elaborate_formula f)
  | Implies (f1, f2) -> Implies (elaborate_formula f1, elaborate_formula f2)
;;

(** Check a refinement body [{v : τ | φ}] for well-formedness: extend
    [env] with [v : τ], type-check [φ] (atoms at [bool]), and translate
    it to the semantic form for storage in the surrounding
    [Types.Refine] node. *)
let check_refinement env v ty form =
  let _, env = Env.add_value { ident = v; scheme = Types.mono ty } env in
  elaborate_formula (Infer_expr.infer_formula env form)
;;

let () = Infer_type_expr.refinement_body_checker := check_refinement
