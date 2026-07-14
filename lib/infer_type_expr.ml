(** Convert source type expressions to internal types *)

module Ty_var_env = struct
  type t = (string * Types.ty) list

  let empty : t = []
  let add name ty (env : t) : t = (name, ty) :: env
end

(** Hook set by [Sem_elab] at module load time to check refinement bodies.
    Lives here (rather than as a direct call to [Sem_elab.check_refinement])
    to break the module-level cycle: elaboration of a refinement formula
    needs [Infer_type_expr] for embedded type annotations inside the body,
    while [Infer_type_expr] needs to check refinement well-formedness. *)
let refinement_body_checker
  : (Env.t -> string -> Types.ty -> Ast.formula Ast.located -> Types.formula) ref
  =
  (ref (fun _ _ _ _ ->
     raise (Infer_error.type_error Ast.dummy_loc "Refinement types are not yet supported")) 
  [@coverage off])
;;

(** Collect free type variables from a type expression, creating fresh
    unification variables for each unique type variable name. *)
let collect_tvars_from_type_expr env te =
  let tvars = ref [] in
  let rec walk (te : Ast.type_expr) =
    match te with
    | Var name ->
      if not (List.mem_assoc name !tvars)
      then tvars := (name, Env.fresh_var env) :: !tvars
    | Con (_, args) -> List.iter walk args
    | Arrow (_, t1, t2) ->
      walk t1;
      walk t2
    | Tuple ts -> List.iter walk ts
    | Refine (_, t, _) -> walk t
  in
  walk te;
  !tvars
;;

(** Convert a source type expression to an internal type, using a
    mapping from type variable names to type variables. Dependent-arrow
    binders are rejected here until a later phase wires up their
    semantics. Refinements are elaborated via the
    [refinement_body_checker] hook and stored in [Types.Refine]. *)
let rec infer_type_expr env (tvar_map : Ty_var_env.t) (te : Ast.type_expr) =
  match te with
  | Var name ->
    (match List.assoc_opt name tvar_map with
     | Some tv -> tv
     | None ->
       raise
         (Infer_error.type_error
            Ast.dummy_loc
            (Printf.sprintf "Unbound type variable %s" name)))
  | Con (name, args) ->
    (match Env.lookup_type name env with
     | Some info -> Types.constr info.ident (List.map (infer_type_expr env tvar_map) args)
     | None ->
       raise
         (Infer_error.type_error Ast.dummy_loc (Printf.sprintf "Unbound type %s" name)))
  | Arrow (None, t1, t2) ->
    Types.Arrow (infer_type_expr env tvar_map t1, infer_type_expr env tvar_map t2)
  | Arrow (Some _, _, _) ->
    raise
      (Infer_error.type_error Ast.dummy_loc "Dependent arrow types are not yet supported")
  | Tuple ts -> Types.Tuple (List.map (infer_type_expr env tvar_map) ts)
  | Refine (v, t, f) ->
    let ty = infer_type_expr env tvar_map t in
    let formula = !refinement_body_checker env v ty f in
    Types.Refine (v, ty, formula)
;;

(** Infer a type scheme from a type expression, collecting type variables
    and converting to an internal type *)
let infer_type_scheme env te =
  let tvar_map = collect_tvars_from_type_expr env te in
  infer_type_expr env tvar_map te
;;
