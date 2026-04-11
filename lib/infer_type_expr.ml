(** Convert source type expressions to internal types *)

module Ty_var_env = struct
  type t = (string * Types.ty) list

  let empty : t = []
  let add name ty (env : t) : t = (name, ty) :: env
end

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
    | Arrow (t1, t2) ->
      walk t1;
      walk t2
    | Tuple ts -> List.iter walk ts
  in
  walk te;
  !tvars
;;

(** Convert a source type expression to an internal type,
    using a mapping from type variable names to type variables *)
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
     | Some info ->
       Types.constr info.type_ident (List.map (infer_type_expr env tvar_map) args)
     | None ->
       raise
         (Infer_error.type_error Ast.dummy_loc (Printf.sprintf "Unbound type %s" name)))
  | Arrow (t1, t2) ->
    Types.Arrow (infer_type_expr env tvar_map t1, infer_type_expr env tvar_map t2)
  | Tuple ts -> Types.Tuple (List.map (infer_type_expr env tvar_map) ts)
;;

(** Infer a type scheme from a type expression, collecting type variables
    and converting to an internal type *)
let infer_type_scheme env te =
  let tvar_map = collect_tvars_from_type_expr env te in
  infer_type_expr env tvar_map te
;;
