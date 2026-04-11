(** Pretty-printing for types *)

(** Assign sequential print names ('a, 'b, ...) to type variables.
    Names are assigned in left-to-right order of first occurrence. *)
let name_of_index i =
  if i < 26
  then "'" ^ String.make 1 (Char.chr (Char.code 'a' + i))
  else "'" ^ string_of_int i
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
  | Types.Constr { constr_args; _ } ->
    List.fold_left collect_vars_in_order acc constr_args
  | Types.Arrow (t1, t2) ->
    let acc = collect_vars_in_order acc t1 in
    collect_vars_in_order acc t2
  | Types.Tuple ts -> List.fold_left collect_vars_in_order acc ts
;;

(** String representation of a type, assigning fresh names to variables *)
let string_of_ty ty =
  let var_names = collect_vars_in_order [] ty in
  let rec go ty =
    let ty = Types.repr ty in
    match ty with
    | Types.Var { id; binding = None; _ } -> name_of_index (List.assoc id var_names)
    | Types.Var { binding = Some _; _ } ->
      failwith "unreachable: repr should have followed binding" [@coverage off]
    | Types.Univar { uid; subst = None } -> name_of_index (List.assoc uid var_names)
    | Types.Univar { subst = Some _; _ } ->
      failwith "unreachable: repr should have followed subst" [@coverage off]
    | Types.Constr { constr_id; constr_args; _ } ->
      let name = Ident.name constr_id in
      (match constr_args with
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
