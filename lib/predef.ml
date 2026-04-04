(** Pre-defined types and operations for the initial environment *)

(** Create initial environment with built-in types and operations *)
let initial_env () =
  let add_builtin_type name env =
    let (info, env) =
      Type_env.add_type { type_ident = name; type_params = []; type_kind = Abstract } env
    in
    (info.type_ident, env)
  in
  let (int_id, env) = add_builtin_type "int" Type_env.empty in
  let (bool_id, env) = add_builtin_type "bool" env in
  let (_unit_id, env) = add_builtin_type "unit" env in
  let int_ty = Types.Constr (int_id, []) in
  let bool_ty = Types.Constr (bool_id, []) in
  let add_binop name ty env =
    let scheme = { Types.quantified = []; body = ty } in
    let (_info, env) = Type_env.add_value { value_ident = name; value_scheme = scheme } env in
    env
  in
  let int_binop = Types.Arrow (int_ty, Types.Arrow (int_ty, int_ty)) in
  let int_cmp = Types.Arrow (int_ty, Types.Arrow (int_ty, bool_ty)) in
  let bool_binop = Types.Arrow (bool_ty, Types.Arrow (bool_ty, bool_ty)) in
  env
  |> add_binop "+" int_binop
  |> add_binop "-" int_binop
  |> add_binop "*" int_binop
  |> add_binop "/" int_binop
  |> add_binop "=" int_cmp
  |> add_binop "<>" int_cmp
  |> add_binop "<" int_cmp
  |> add_binop "<=" int_cmp
  |> add_binop ">" int_cmp
  |> add_binop ">=" int_cmp
  |> add_binop "&&" bool_binop
  |> add_binop "||" bool_binop
;;
