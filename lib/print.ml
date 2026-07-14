(** Pretty-printing for types *)

(** Assign sequential print names ('a, 'b, ..., 'z, 'a1, 'b1, ...) to
    type variables. Names are assigned in left-to-right order of first
    occurrence. *)
let name_of_index i =
  let letter = String.make 1 (Char.chr (Char.code 'a' + (i mod 26))) in
  let suffix = i / 26 in
  if suffix = 0 then "'" ^ letter else "'" ^ letter ^ string_of_int suffix
;;

(** Collect all free type variables in order of first occurrence *)
let rec collect_vars_in_order acc ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var { id; binding = None; _ } ->
    if List.mem_assoc id acc then acc else acc @ [ id, List.length acc ]
  | Types.Var { binding = Some _; _ } -> assert false [@coverage off]
  | Types.Univar { uid; subst = None } ->
    if List.mem_assoc uid acc then acc else acc @ [ uid, List.length acc ]
  | Types.Univar { subst = Some _; _ } -> assert false [@coverage off]
  | Types.Constr { args; _ } -> List.fold_left collect_vars_in_order acc args
  | Types.Arrow (t1, t2) ->
    let acc = collect_vars_in_order acc t1 in
    collect_vars_in_order acc t2
  | Types.Tuple ts -> List.fold_left collect_vars_in_order acc ts
  | Types.Refine (_, inner, _) -> collect_vars_in_order acc inner
;;

(** Render a type using the given variable name assignments. *)
let rec render_ty var_names ty =
  let ty = Types.repr ty in
  match ty with
  | Types.Var { id; binding = None; _ } -> name_of_index (List.assoc id var_names)
  | Types.Var { binding = Some _; _ } ->
    failwith "unreachable: repr should have followed binding" [@coverage off]
  | Types.Univar { uid; subst = None } -> name_of_index (List.assoc uid var_names)
  | Types.Univar { subst = Some _; _ } ->
    failwith "unreachable: repr should have followed subst" [@coverage off]
  | Types.Constr { id; args; _ } ->
    let name = Ident.name id in
    (match args with
     | [] -> name
     | [ arg ] ->
       (match Types.repr arg with
        | Types.Arrow _ | Types.Tuple _ -> "(" ^ render_ty var_names arg ^ ") " ^ name
        | _ -> render_ty var_names arg ^ " " ^ name)
     | args ->
       let arg_str =
         String.concat
           ", "
           (List.map
              (fun t ->
                match Types.repr t with
                | Types.Arrow _ | Types.Tuple _ -> "(" ^ render_ty var_names t ^ ")"
                | _ -> render_ty var_names t)
              args)
       in
       "(" ^ arg_str ^ ") " ^ name)
  | Types.Arrow (t1, t2) ->
    let s1 =
      match Types.repr t1 with
      | Types.Arrow _ -> "(" ^ render_ty var_names t1 ^ ")"
      | _ -> render_ty var_names t1
    in
    s1 ^ " -> " ^ render_ty var_names t2
  | Types.Tuple ts ->
    String.concat
      " * "
      (List.map
         (fun t ->
           match Types.repr t with
           | Types.Arrow _ -> "(" ^ render_ty var_names t ^ ")"
           | _ -> render_ty var_names t)
         ts)
  | Types.Refine (v, body, f) ->
    Printf.sprintf
      "{%s : %s | %s}"
      v
      (render_ty var_names body)
      (render_formula var_names f)

and render_expr var_names (e : Types.expr) =
  match e.desc with
  | Var ident -> Ident.name ident
  | Lit (Int n) -> string_of_int n
  | Lit (Bool b) -> string_of_bool b
  | Lit Unit -> "()"
  | App _ ->
    (match binop_application e with
     | Some (op, l, r) ->
       render_expr_atomic var_names l ^ " " ^ op ^ " " ^ render_expr_atomic var_names r
     | None -> render_app var_names e)
  | Tuple es -> "(" ^ String.concat ", " (List.map (render_expr var_names) es) ^ ")"
  | Con (ident, []) -> Ident.name ident
  | Con (ident, args) ->
    Ident.name ident
    ^ "("
    ^ String.concat ", " (List.map (render_expr var_names) args)
    ^ ")"
  | If (c, t, e) ->
    Printf.sprintf
      "if %s then %s else %s end"
      (render_expr var_names c)
      (render_expr var_names t)
      (render_expr var_names e)
  | Fun (pat, body) ->
    Printf.sprintf "fun %s -> %s" (render_pattern_atomic pat) (render_expr var_names body)
  | Let (pat, e1, e2) ->
    Printf.sprintf
      "let %s = %s in %s"
      (render_pattern pat)
      (render_expr var_names e1)
      (render_expr var_names e2)
  | Let_rec (ident, e1, e2) ->
    Printf.sprintf
      "let rec %s = %s in %s"
      (Ident.name ident)
      (render_expr var_names e1)
      (render_expr var_names e2)
  | Match (scrutinee, cases) ->
    let case_strs =
      List.map
        (fun (pat, body) ->
          Printf.sprintf "| %s -> %s" (render_pattern pat) (render_expr var_names body))
        cases
    in
    Printf.sprintf
      "match %s with %s end"
      (render_expr var_names scrutinee)
      (String.concat " " case_strs)

and render_app var_names (e : Types.expr) =
  match e.desc with
  | App (f, a) -> render_app var_names f ^ " " ^ render_expr_atomic var_names a
  | _ -> render_expr_atomic var_names e

and render_expr_atomic var_names (e : Types.expr) =
  match e.desc with
  | Var _ | Lit _ | Tuple _ | Con (_, []) -> render_expr var_names e
  | _ -> "(" ^ render_expr var_names e ^ ")"

and render_pattern (p : Types.pattern) =
  match p.pat_desc with
  | Var ident -> Ident.name ident
  | Any -> "_"
  | Lit (Int n) -> string_of_int n
  | Lit (Bool b) -> string_of_bool b
  | Lit Unit -> "()"
  | Con (ident, []) -> Ident.name ident
  | Con (ident, args) ->
    Ident.name ident ^ "(" ^ String.concat ", " (List.map render_pattern args) ^ ")"
  | Tuple ps -> "(" ^ String.concat ", " (List.map render_pattern ps) ^ ")"

and render_pattern_atomic (p : Types.pattern) =
  match p.pat_desc with
  | Var _ | Any | Lit _ | Con (_, []) | Tuple _ -> render_pattern p
  | _ -> "(" ^ render_pattern p ^ ")"

and binop_application (e : Types.expr) =
  match e.desc with
  | App ({ desc = App ({ desc = Var op; _ }, left); _ }, right)
    when is_binop (Ident.name op) -> Some (Ident.name op, left, right)
  | _ -> None

and is_binop = function
  | "+" | "-" | "*" | "/" | "=" | "<>" | "<" | "<=" | ">" | ">=" | "&&" | "||" -> true
  | _ -> false

and render_formula var_names f =
  match f with
  | Types.Atom e -> render_expr var_names e
  | Eq (l, r) -> render_expr var_names l ^ " = " ^ render_expr var_names r
  | And (f1, f2) ->
    render_formula_atomic var_names f1 ^ " && " ^ render_formula_atomic var_names f2
  | Or (f1, f2) ->
    render_formula_atomic var_names f1 ^ " || " ^ render_formula_atomic var_names f2
  | Not f -> "not " ^ render_formula_atomic var_names f
  | Implies (f1, f2) ->
    render_formula_atomic var_names f1 ^ " ==> " ^ render_formula_atomic var_names f2

and render_formula_atomic var_names f =
  match f with
  | Types.Atom _ | Eq _ -> render_formula var_names f
  | _ -> "(" ^ render_formula var_names f ^ ")"
;;

(** String representation of a type, assigning fresh names to variables *)
let string_of_ty ty =
  let var_names = collect_vars_in_order [] ty in
  render_ty var_names ty
;;

(** String representations of two types, sharing variable names across
    them so occurrences of the same variable print with the same name. *)
let string_of_ty_pair t1 t2 =
  let var_names = collect_vars_in_order [] t1 in
  let var_names = collect_vars_in_order var_names t2 in
  render_ty var_names t1, render_ty var_names t2
;;

(** String representation of a type scheme, with explicit quantification.
    Quantified variables are named first in the order they appear in the
    scheme's [quantified] list. *)
let string_of_scheme (scheme : Types.scheme) =
  let var_names = List.mapi (fun i (uv : Types.univar) -> uv.uid, i) scheme.quantified in
  let var_names = collect_vars_in_order var_names scheme.body in
  let body_str = render_ty var_names scheme.body in
  match scheme.quantified with
  | [] -> body_str
  | _ ->
    let quant_str =
      String.concat
        " "
        (List.map
           (fun (uv : Types.univar) -> name_of_index (List.assoc uv.uid var_names))
           scheme.quantified)
    in
    quant_str ^ ". " ^ body_str
;;

(** String representation of a type declaration's header, including
    parameter variance prefixes. Single-parameter types render as
    [+'a list]; multi-parameter types render as [(+'a, -'b) f]. *)
let string_of_type_decl ~params ~name =
  match params with
  | [] -> name
  | [ (_, v) ] ->
    Printf.sprintf "%s%s %s" (Variance.to_short_string v) (name_of_index 0) name
  | _ ->
    let parts =
      List.mapi (fun i (_, v) -> Variance.to_short_string v ^ name_of_index i) params
    in
    Printf.sprintf "(%s) %s" (String.concat ", " parts) name
;;

(** String representation of a constructor's signature. *)
let string_of_constructor ~params ~args ~result =
  let var_names = List.mapi (fun i (uv : Types.univar) -> uv.uid, i) params in
  let var_names = List.fold_left collect_vars_in_order var_names args in
  let var_names = collect_vars_in_order var_names result in
  let result_str = render_ty var_names result in
  match args with
  | [] -> result_str
  | _ ->
    let arg_strs =
      List.map
        (fun t ->
          match Types.repr t with
          | Types.Arrow _ | Types.Tuple _ -> "(" ^ render_ty var_names t ^ ")"
          | _ -> render_ty var_names t)
        args
    in
    String.concat " * " arg_strs ^ " -> " ^ result_str
;;
