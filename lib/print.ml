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
;;

(** Render a type using the given variable name assignments. *)
let render_ty var_names ty =
  let rec go ty =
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
          | Types.Arrow _ | Types.Tuple _ -> "(" ^ go arg ^ ") " ^ name
          | _ -> go arg ^ " " ^ name)
       | args ->
         let arg_str =
           String.concat
             ", "
             (List.map
                (fun t ->
                  match Types.repr t with
                  | Types.Arrow _ | Types.Tuple _ -> "(" ^ go t ^ ")"
                  | _ -> go t)
                args)
         in
         "(" ^ arg_str ^ ") " ^ name)
    | Types.Arrow (t1, t2) ->
      let s1 =
        match Types.repr t1 with
        | Types.Arrow _ -> "(" ^ go t1 ^ ")"
        | _ -> go t1
      in
      s1 ^ " -> " ^ go t2
    | Types.Tuple ts ->
      String.concat
        " * "
        (List.map
           (fun t ->
             match Types.repr t with
             | Types.Arrow _ -> "(" ^ go t ^ ")"
             | _ -> go t)
           ts)
  in
  go ty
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
