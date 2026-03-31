(** Type system for Rox *)

(** Type variables with mutable bindings for unification *)
type type_var =
  { id : int (** Unique identifier *)
  ; mutable binding : ty option (** Unification state *)
  ; mutable level : int (** For let-polymorphism *)
  }

(** Internal type representation *)
and ty =
  | Var of type_var (** Unification variable *)
  | Con of string (** Type constructor: int, bool, unit *)
  | Arrow of ty * ty (** Function type *)
  | Tuple of ty list (** Tuple type *)
  | App of ty list * string (** Type application: 'a list *)
[@@deriving sexp, compare]

(** Type schemes for polymorphism *)
type scheme =
  { quantified : type_var list (** Forall 'a 'b. ... *)
  ; body : ty (** The type body *)
  }
[@@deriving sexp, compare]

(** Global counter for generating fresh type variables *)
let type_var_counter = ref 0

(** Global level for let-polymorphism *)
let current_level = ref 0

(** Reset the type variable counter (for testing) *)
let reset_type_var_counter () = type_var_counter := 0

(** Reset the level (for testing) *)
let reset_level () = current_level := 0

(** Enter a new level (for let-polymorphism) *)
let enter_level () = incr current_level

(** Exit a level (for let-polymorphism) *)
let exit_level () = decr current_level

(** Get the current level *)
let get_current_level () = !current_level

(** Create a fresh type variable *)
let fresh_var () =
  let id = !type_var_counter in
  incr type_var_counter;
  Var { id; binding = None; level = !current_level }
;;

(** Create multiple fresh type variables *)
let fresh_vars n =
  let rec loop acc = function
    | 0 -> List.rev acc
    | n -> loop (fresh_var () :: acc) (n - 1)
  in
  loop [] n
;;

(** Follow type variable bindings to the representative *)
let rec repr = function
  | Var { binding = Some ty; _ } -> repr ty
  | ty -> ty
;;

(** String representation of types for error messages *)
let rec string_of_ty ty =
  let ty = repr ty in
  match ty with
  | Var { id; binding = None; _ } ->
    (* Use letters for type variables *)
    if id < 26
    then "'" ^ String.make 1 (Char.chr (Char.code 'a' + id))
    else "'" ^ string_of_int id
  | Var { binding = Some _; _ } -> failwith "unreachable: repr should have followed binding"
  | Con name -> name
  | Arrow (t1, t2) ->
    let s1 =
      match repr t1 with
      | Arrow _ -> "(" ^ string_of_ty t1 ^ ")"
      | _ -> string_of_ty t1
    in
    s1 ^ " -> " ^ string_of_ty t2
  | Tuple ts ->
    String.concat " * " (List.map (fun t ->
      match repr t with
      | Arrow _ -> "(" ^ string_of_ty t ^ ")"
      | _ -> string_of_ty t
    ) ts)
  | App (args, name) ->
    (match args with
     | [] -> name
     | [ arg ] ->
       (match repr arg with
        | Arrow _ | Tuple _ -> "(" ^ string_of_ty arg ^ ") " ^ name
        | _ -> string_of_ty arg ^ " " ^ name)
     | args ->
       let arg_str =
         String.concat ", "
           (List.map
              (fun t ->
                match repr t with
                | Arrow _ | Tuple _ -> "(" ^ string_of_ty t ^ ")"
                | _ -> string_of_ty t)
              args)
       in
       "(" ^ arg_str ^ ") " ^ name)
;;

(** Check if a type variable occurs in a type (for occurs check) *)
let rec occurs tvar ty =
  let ty = repr ty in
  match ty with
  | Var tvar' -> tvar.id = tvar'.id
  | Con _ -> false
  | Arrow (t1, t2) -> occurs tvar t1 || occurs tvar t2
  | Tuple ts -> List.exists (occurs tvar) ts
  | App (args, _) -> List.exists (occurs tvar) args
;;

(** Adjust levels of type variables for let-polymorphism *)
let rec adjust_level target_level ty =
  let ty = repr ty in
  match ty with
  | Var tvar when tvar.level > target_level -> tvar.level <- target_level
  | Var _ -> ()
  | Con _ -> ()
  | Arrow (t1, t2) ->
    adjust_level target_level t1;
    adjust_level target_level t2
  | Tuple ts -> List.iter (adjust_level target_level) ts
  | App (args, _) -> List.iter (adjust_level target_level) args
;;

(** Generalize a type into a type scheme *)
let generalize level ty =
  let ty = repr ty in
  let rec collect_vars ty =
    let ty = repr ty in
    match ty with
    | Var tvar when tvar.level > level && Option.is_none tvar.binding -> [ tvar ]
    | Var _ -> []
    | Con _ -> []
    | Arrow (t1, t2) -> collect_vars t1 @ collect_vars t2
    | Tuple ts -> List.concat_map collect_vars ts
    | App (args, _) -> List.concat_map collect_vars args
  in
  let vars = collect_vars ty in
  (* Remove duplicates *)
  let rec remove_dups seen = function
    | [] -> []
    | v :: vs ->
      if List.exists (fun v' -> v.id = v'.id) seen
      then remove_dups seen vs
      else v :: remove_dups (v :: seen) vs
  in
  let quantified = remove_dups [] vars in
  { quantified; body = ty }
;;

(** Instantiate a type scheme with fresh type variables *)
let instantiate scheme =
  let subst =
    List.map (fun tvar -> tvar.id, fresh_var ()) scheme.quantified
  in
  let rec subst_ty ty =
    let ty = repr ty in
    match ty with
    | Var tvar ->
      (match List.assoc_opt tvar.id subst with
       | Some ty' -> ty'
       | None -> ty)
    | Con _ -> ty
    | Arrow (t1, t2) -> Arrow (subst_ty t1, subst_ty t2)
    | Tuple ts -> Tuple (List.map subst_ty ts)
    | App (args, name) -> App (List.map subst_ty args, name)
  in
  subst_ty scheme.body
;;

(** Check if two types are equal (after following bindings) *)
let rec equal_types t1 t2 =
  let t1 = repr t1 in
  let t2 = repr t2 in
  match t1, t2 with
  | Var tv1, Var tv2 -> tv1.id = tv2.id
  | Con n1, Con n2 -> n1 = n2
  | Arrow (a1, r1), Arrow (a2, r2) -> equal_types a1 a2 && equal_types r1 r2
  | Tuple ts1, Tuple ts2 ->
    List.length ts1 = List.length ts2 && List.for_all2 equal_types ts1 ts2
  | App (args1, n1), App (args2, n2) ->
    n1 = n2
    && List.length args1 = List.length args2
    && List.for_all2 equal_types args1 args2
  | _ -> false
;;

(** Convert AST type expression to internal type *)
let rec type_expr_to_ty = function
  | Ast.Var name ->
    (* Type variables in source are just names, we'll handle them in the type environment *)
    Con name (* This is a placeholder - proper handling requires a type variable environment *)
  | Ast.Con name -> Con name
  | Ast.Arrow (t1, t2) -> Arrow (type_expr_to_ty t1, type_expr_to_ty t2)
  | Ast.Tuple ts -> Tuple (List.map type_expr_to_ty ts)
  | Ast.App (args, name) -> App (List.map type_expr_to_ty args, name)
;;
