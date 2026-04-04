(* CR: This file needs an mli file. Never make an ml file without an mli file. *)

(** Unification algorithm for type inference *)

exception Unification_error of Types.ty * Types.ty * string

(** Unify two types *)
let rec unify t1 t2 =
  let t1 = Types.repr t1 in
  let t2 = Types.repr t2 in
  match t1, t2 with
  | Types.Var tv1, Types.Var tv2 when tv1.id = tv2.id -> ()
  | Types.Var tv, t | t, Types.Var tv ->
    if Types.occurs tv t
    then raise (Unification_error (t1, t2, "Occurs check failed (infinite type)"))
    else (
      Types.adjust_level tv.level t;
      tv.binding <- Some t)
  | Types.Con id1, Types.Con id2 ->
    if not (Ident.equal id1 id2)
    then raise (Unification_error (t1, t2, "Type mismatch"))
  | Types.Arrow (a1, r1), Types.Arrow (a2, r2) ->
    unify a1 a2;
    unify r1 r2
  | Types.Tuple ts1, Types.Tuple ts2 ->
    if List.length ts1 <> List.length ts2
    then raise (Unification_error (t1, t2, "Tuple arity mismatch"))
    else List.iter2 unify ts1 ts2
  | Types.App (args1, id1), Types.App (args2, id2) ->
    if not (Ident.equal id1 id2)
    then raise (Unification_error (t1, t2, "Type constructor mismatch"))
    else if List.length args1 <> List.length args2
    then raise (Unification_error (t1, t2, "Type application arity mismatch"))
    else List.iter2 unify args1 args2
  | _ -> raise (Unification_error (t1, t2, "Type mismatch"))
;;
