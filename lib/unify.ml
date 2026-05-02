(** First-order unification with occurs check.

    The two key invariants on [Unbound (id, level)] cells are:

    1. an unbound variable never appears on the left-hand side of its own
       linking chain (occurs check),
    2. the [level] field is always less than or equal to the levels of any
       variables it may eventually be unified with — the [adjust_levels]
       routine below lowers levels on the fly to preserve this invariant. *)

open Types

exception Type_error of string

let error fmt = Printf.ksprintf (fun s -> raise (Type_error s)) fmt

(** Walk through [t], lowering the level of any [Unbound] cell whose level is
    greater than [lvl] down to [lvl].  Also performs the occurs check: if we
    encounter the cell [tvr] itself, raise an error. *)
let rec adjust_levels tvr id lvl t =
  match repr t with
  | TVar ({ contents = Unbound (id', lvl') } as r) ->
      if id' = id then error "occurs check failed (variable %d)" id;
      if lvl' > lvl then r := Unbound (id', lvl)
      (* otherwise the variable is already at a shallow enough level *)
      ; ignore tvr
  | TVar { contents = Generic _ } ->
      (* Generic variables come from instantiation; they have no level. *)
      ()
  | TVar { contents = Link _ } -> assert false  (* repr removed links *)
  | TCon _ -> ()
  | TArr (a, b) ->
      adjust_levels tvr id lvl a;
      adjust_levels tvr id lvl b
  | TTup ts | TApp (_, ts) ->
      List.iter (adjust_levels tvr id lvl) ts
  | TRec fs ->
      List.iter (fun (_, t) -> adjust_levels tvr id lvl t) fs

(** Unify two types.  On success the two types are made structurally equal
    by linking metavariables; on failure raises [Type_error]. *)
let rec unify t1 t2 =
  if t1 == t2 then ()
  else match repr t1, repr t2 with
  | TVar ({ contents = Unbound (id, lvl) } as r1),
    (TVar ({ contents = Unbound (id', _) }) as t) when id = id' ->
      ignore r1; ignore lvl; ignore t; ()
  | TVar ({ contents = Unbound (id, lvl) } as r), t
  | t, TVar ({ contents = Unbound (id, lvl) } as r) ->
      adjust_levels r id lvl t;
      r := Link t
  | TCon a, TCon b when a = b -> ()
  | TArr (a1, b1), TArr (a2, b2) ->
      unify a1 a2;
      unify b1 b2
  | TTup ts1, TTup ts2 ->
      if List.length ts1 <> List.length ts2 then
        error "tuple arity mismatch: %d vs %d"
          (List.length ts1) (List.length ts2);
      List.iter2 unify ts1 ts2
  | TApp (n1, ts1), TApp (n2, ts2) when n1 = n2 ->
      List.iter2 unify ts1 ts2
  | TRec fs1, TRec fs2 ->
      (* Records unify field-wise; we sort by field name first so that
         {a = 1; b = 2} unifies with {b = 2; a = 1}. *)
      let s1 = List.sort compare fs1 in
      let s2 = List.sort compare fs2 in
      let rec go = function
        | [], [] -> ()
        | (n1, t1) :: r1, (n2, t2) :: r2 when n1 = n2 ->
            unify t1 t2; go (r1, r2)
        | (n, _) :: _, _ -> error "record missing field %s" n
        | _, (n, _) :: _ -> error "record missing field %s" n
      in
      go (s1, s2)
  | a, b ->
      error "cannot unify %s with %s" (Pretty.show_ty a) (Pretty.show_ty b)
