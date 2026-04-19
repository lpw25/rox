(** Pattern exhaustiveness checking (Maranget's usefulness algorithm,
    specialised to the exhaustiveness question only). *)

(** Pattern heads: variant constructors, tuples of a given arity, and
    literal values (which behave like zero-ary constructors). *)
type head =
  | H_con of Ident.constructor_ident
  | H_tuple of int
  | H_int of int
  | H_bool of bool
  | H_unit

(** Simple patterns used by the algorithm. [Var]/[Any]/[Constraint] all
    collapse into [Wild]. *)
type sp =
  | Wild
  | Con of head * sp list

let head_eq h1 h2 =
  match h1, h2 with
  | H_con a, H_con b -> Ident.equal a b
  | H_tuple a, H_tuple b -> a = b
  | H_int a, H_int b -> a = b
  | H_bool a, H_bool b -> Bool.equal a b
  | H_unit, H_unit -> true
  (* Different-variant cases cannot arise in well-typed matrices because
     every column is typed homogeneously. *)
  | _ -> assert false [@coverage off]
;;

let head_arity env = function
  | H_con id ->
    let info = Env.find_constructor id env in
    (match info.con_arg with
     | Some _ -> 1
     | None -> 0)
  | H_tuple n -> n
  (* [H_int] never reaches here: [int] has an [Infinite] signature, so
     literal heads are never iterated through [try_each] or taken from
     a finite signature. *)
  | H_int _ -> assert false [@coverage off]
  | H_bool _ -> 0
  | H_unit -> 0
;;

let rec of_pattern env (p : Ast.pattern Ast.located) : sp =
  match p.value with
  | Var _ | Any -> Wild
  | Lit (Int n) -> Con (H_int n, [])
  | Lit (Bool b) -> Con (H_bool b, [])
  | Lit Unit -> Con (H_unit, [])
  | Con (name, None) ->
    (match Env.lookup_constructor name env with
     | Some info -> Con (H_con info.con_ident, [])
     | None -> assert false [@coverage off])
  | Con (name, Some arg) ->
    (match Env.lookup_constructor name env with
     | Some info -> Con (H_con info.con_ident, [ of_pattern env arg ])
     | None -> assert false [@coverage off])
  | Tuple ps -> Con (H_tuple (List.length ps), List.map (of_pattern env) ps)
  | Constraint (p, _) -> of_pattern env p
;;

(** The set of heads a type can be constructed with. [Infinite] covers
    types with effectively unbounded constructors (int) and types where
    the set is not known (type variables, abstract types). *)
type signature =
  | Finite of head list
  | Infinite

let signature env ty =
  let ty = Unify.expand_head env (Types.repr ty) in
  match ty with
  | Types.Tuple tys -> Finite [ H_tuple (List.length tys) ]
  (* Function/variable/univar types cannot appear here: [signature] is
     only consulted for columns that contain at least one non-wildcard
     pattern, which forces the column's type to a concrete shape. *)
  | Types.Arrow _ | Types.Var _ | Types.Univar _ -> assert false [@coverage off]
  | Types.Constr c ->
    let info = Env.find_type c.constr_id env in
    (match info.type_kind with
     | Env.Variant cons ->
       Finite (List.map (fun (ci : _ Env.constructor_info) -> H_con ci.con_ident) cons)
     | Env.Abstract ->
       (match Ident.name c.constr_id with
        | "bool" -> Finite [ H_bool true; H_bool false ]
        | "unit" -> Finite [ H_unit ]
        | _ -> Infinite)
     | Env.Alias _ -> assert false [@coverage off])
;;

let sub_types env ty head =
  let ty = Unify.expand_head env (Types.repr ty) in
  match head with
  | H_con id ->
    let con_info = Env.find_constructor id env in
    (match con_info.con_arg with
     | None -> []
     | Some arg_ty ->
       (match ty with
        | Types.Constr c ->
          let type_info = Env.find_type c.constr_id env in
          [ Unify.substitute type_info.type_params c.constr_args arg_ty ]
        | _ -> assert false [@coverage off]))
  | H_tuple _ ->
    (match ty with
     | Types.Tuple tys -> tys
     | _ -> assert false [@coverage off])
  (* See [head_arity]: [H_int] is never reached. *)
  | H_int _ -> assert false [@coverage off]
  | H_bool _ -> []
  | H_unit -> []
;;

let wilds n = List.init n (fun _ -> Wild)

(** Rows whose first pattern matches [head], with [head]'s sub-patterns
    pushed to the front of each surviving row. *)
let specialize env head rows =
  let arity = head_arity env head in
  List.filter_map
    (fun row ->
      match row with
      | [] -> assert false [@coverage off]
      | Wild :: rest -> Some (wilds arity @ rest)
      | Con (h, args) :: rest -> if head_eq h head then Some (args @ rest) else None)
    rows
;;

(** Rows whose first pattern is a wildcard, with that column stripped. *)
let default rows =
  List.filter_map
    (fun row ->
      match row with
      | [] -> assert false [@coverage off]
      | Wild :: rest -> Some rest
      | Con _ :: _ -> None)
    rows
;;

let column_heads rows =
  List.fold_left
    (fun acc row ->
      match row with
      | [] -> assert false [@coverage off]
      | Wild :: _ -> acc
      | Con (h, _) :: _ -> if List.exists (head_eq h) acc then acc else h :: acc)
    []
    rows
;;

let missing_from present = function
  | Infinite -> None
  | Finite heads -> List.find_opt (fun h -> not (List.exists (head_eq h) present)) heads
;;

let rec split_at n lst =
  if n = 0
  then [], lst
  else (
    match lst with
    | [] -> assert false [@coverage off]
    | x :: xs ->
      let a, b = split_at (n - 1) xs in
      x :: a, b)
;;

(** Return [Some witness] — a list of simple patterns, one per column —
    that no row in [rows] matches, or [None] if [rows] covers every value
    of the given column types. *)
let rec find_witness env tys rows =
  match tys with
  | [] -> if rows = [] then Some [] else None
  | ty :: tys' ->
    let heads = column_heads rows in
    if heads = []
    then
      (* First column is all wildcards: reduce to the remaining columns. *)
      Option.map (fun w -> Wild :: w) (find_witness env tys' (default rows))
    else (
      let sig_ = signature env ty in
      match missing_from heads sig_ with
      | Some missing_h ->
        let arity = head_arity env missing_h in
        Option.map
          (fun w -> Con (missing_h, wilds arity) :: w)
          (find_witness env tys' (default rows))
      | None ->
        (match sig_ with
         | Infinite ->
           Option.map (fun w -> Wild :: w) (find_witness env tys' (default rows))
         | Finite _ ->
           let rec try_each = function
             | [] -> None
             | h :: rest ->
               let arity = head_arity env h in
               let sub_tys = sub_types env ty h in
               let new_rows = specialize env h rows in
               (match find_witness env (sub_tys @ tys') new_rows with
                | Some w ->
                  let sub_args, rest_w = split_at arity w in
                  Some (Con (h, sub_args) :: rest_w)
                | None -> try_each rest)
           in
           try_each heads))
;;

let rec string_of_sp p =
  match p with
  | Wild -> "_"
  (* [H_int] heads never reach the witness: [int] has an [Infinite]
     signature so specific literals are never chosen as missing heads. *)
  | Con (H_int _, []) -> assert false [@coverage off]
  | Con (H_bool true, []) -> "true"
  | Con (H_bool false, []) -> "false"
  | Con (H_unit, []) -> "()"
  | Con (H_con id, []) -> Ident.name id
  | Con (H_con id, [ arg ]) -> Ident.name id ^ " " ^ paren_if_app arg
  | Con (H_tuple _, args) -> "(" ^ String.concat ", " (List.map string_of_sp args) ^ ")"
  | Con _ -> assert false [@coverage off]

and paren_if_app p =
  match p with
  | Con (H_con _, _ :: _) -> "(" ^ string_of_sp p ^ ")"
  | _ -> string_of_sp p
;;

let check env loc ty patterns =
  let rows = List.map (fun p -> [ of_pattern env p ]) patterns in
  match find_witness env [ ty ] rows with
  | None -> ()
  | Some [ w ] ->
    raise
      (Infer_error.type_error
         loc
         (Printf.sprintf
            "Pattern match is not exhaustive.\nExample value not matched: %s"
            (string_of_sp w)))
  | Some _ -> assert false [@coverage off]
;;
