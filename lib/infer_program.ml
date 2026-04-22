(** Top-level program type inference *)

let process_declaration env decl =
  match decl with
  | Ast.Type td -> Infer_type_decl.process_type_decl env td
  | Ast.Val vd ->
    (match vd.value with
     | Ast.Fun { is_rec = true; name; params; body } ->
       if params = [] && not (Infer_expr.is_fun body.value)
       then
         raise
           (Infer_error.type_error body.loc "Recursive definitions must be functions");
       let tv = Env.fresh_var env in
       let rec_info, rec_env =
         Env.add_value { ident = name; scheme = Types.mono tv } env
       in
       let inner_env = Env.enter_level rec_env in
       let expr_ty = Infer_expr.infer_fun inner_env params body in
       Infer_expr.unify_expr inner_env body.loc tv expr_ty;
       let gen_scheme = Unify.generalize env tv in
       let env =
         Env.set_value { ident = rec_info.ident; scheme = gen_scheme } env
       in
       Env.add_user_value name gen_scheme env
     | Ast.Fun { is_rec = false; name; params; body } ->
       let inner_env = Env.enter_level env in
       let ty = Infer_expr.infer_fun inner_env params body in
       let can_generalize = params <> [] || Infer_expr.is_value body.value in
       let scheme = if can_generalize then Unify.generalize env ty else Types.mono ty in
       let _, env = Env.add_value { ident = name; scheme } env in
       Env.add_user_value name scheme env
     | Ast.Bind { pat; body } ->
       let inner_env = Env.enter_level env in
       let expr_ty = Infer_expr.infer_expr inner_env body in
       let can_generalize = Infer_expr.is_value body.value in
       let pat_ty, bindings = Infer_pattern.infer_pattern inner_env pat in
       Infer_expr.unify_expr inner_env pat.loc pat_ty expr_ty;
       Exhaustive.check inner_env pat.loc pat_ty [ pat ];
       (* Generalize the expression type once — all pattern binding
          types share the same univars via unification. *)
       let expr_scheme =
         if can_generalize then Unify.generalize env expr_ty else Types.mono expr_ty
       in
       let env =
         List.fold_left
           (fun env (name, ty) ->
             let binding_scheme = Types.poly expr_scheme.quantified ty in
             let _, env =
               Env.add_value { ident = name; scheme = binding_scheme } env
             in
             Env.add_user_value name binding_scheme env)
           env
           bindings
       in
       if bindings = [] then Env.add_user_value "_" (Types.mono expr_ty) env else env)
;;

(** Extend an environment with the given program declarations. *)
let extend_env env (program : Ast.program) : Env.t =
  List.fold_left process_declaration env program
;;

(** Extend an environment with top-level declarations from a source string. *)
let extend_env_from_string env src : Env.t =
  let lexbuf = Lexing.from_string src in
  let program = Parser.program Lexer.token lexbuf in
  extend_env env program
;;

(** Infer types for a program (list of declarations) *)
let infer_program (program : Ast.program) : Env.t =
  (* Reset type variable counter for consistent output *)
  Types.reset_type_var_counter ();
  Ident.reset_counters ();
  extend_env (Predef.initial_env ()) program
;;
