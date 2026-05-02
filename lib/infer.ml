(** Algorithm W with let-polymorphism and the value restriction.

    The environment maps variable names to {b type schemes}.  Schemes are
    instantiated at every variable occurrence, producing fresh metavariables
    in place of their generic ones.

    Generalization is level-based: a metavariable can be generalized at the
    point of a [let] iff its level is strictly greater than the current level
    after we have left the [let]'s right-hand side. *)

open Types
open Ast

module Env = Map.Make (String)

type env = scheme Env.t

let empty : env = Env.empty

(* ------------------------------------------------------------------ *)
(* Instantiation                                                       *)
(* ------------------------------------------------------------------ *)

(** Replace every quantified generic variable in [s] with a fresh
    metavariable at the current level. *)
let instantiate (s : scheme) : ty =
  let tbl = Hashtbl.create (List.length s.vars) in
  List.iter (fun id -> Hashtbl.add tbl id (fresh_var ())) s.vars;
  let rec go t =
    match repr t with
    | TVar { contents = Generic id } ->
        (match Hashtbl.find_opt tbl id with
         | Some t' -> t'
         | None    -> t)
    | TVar _ -> t
    | TCon _ -> t
    | TArr (a, b) -> TArr (go a, go b)
    | TTup ts -> TTup (List.map go ts)
    | TApp (n, ts) -> TApp (n, List.map go ts)
    | TRec fs -> TRec (List.map (fun (k, t) -> (k, go t)) fs)
  in
  go s.body

(* ------------------------------------------------------------------ *)
(* Generalization                                                      *)
(* ------------------------------------------------------------------ *)

(** Collect every metavariable in [t] whose level is deeper than the current
    level — these are the candidates for generalization.  A variable's level
    is compared against [!current_level]; if it is strictly greater it is
    promoted to [Generic]. *)
let generalize (t : ty) : scheme =
  let vars = ref [] in
  let rec go t =
    match repr t with
    | TVar ({ contents = Unbound (id, lvl) } as r) ->
        if lvl > !current_level then begin
          r := Generic id;
          if not (List.mem id !vars) then vars := id :: !vars
        end
    | TVar { contents = Generic _ } -> ()
    | TVar { contents = Link _ } -> assert false
    | TCon _ -> ()
    | TArr (a, b) -> go a; go b
    | TTup ts | TApp (_, ts) -> List.iter go ts
    | TRec fs -> List.iter (fun (_, t) -> go t) fs
  in
  go t;
  { vars = List.rev !vars; body = t }

(** Trivial scheme: do not generalize.  Used for non-value [let]
    right-hand sides under the value restriction. *)
let dont_generalize (t : ty) : scheme = mono t

(* ------------------------------------------------------------------ *)
(* Pattern binding                                                     *)
(* ------------------------------------------------------------------ *)

(** Bind [pat] against [ty] in [env].  Adds one mono-scheme entry per
    variable in [pat]. *)
let rec bind_pat (env : env) (p : pat) (t : ty) : env =
  match p with
  | PWild -> env
  | PVar x -> Env.add x (mono t) env
  | PTup ps ->
      let ts = List.map (fun _ -> fresh_var ()) ps in
      Unify.unify t (TTup ts);
      List.fold_left2 bind_pat env ps ts

(* ------------------------------------------------------------------ *)
(* Built-in primitives                                                 *)
(* ------------------------------------------------------------------ *)

let initial_env : env =
  let a () = TVar (ref (Generic (gensym ()))) in
  let bin t = TArr (t, TArr (t, t)) in
  let entries =
    let av = a () in
    [ "+",   { vars = [];                  body = bin t_int };
      "-",   { vars = [];                  body = bin t_int };
      "*",   { vars = [];                  body = bin t_int };
      "/",   { vars = [];                  body = bin t_int };
      "=",   (let v = a () in
              { vars = [match v with TVar{contents=Generic i}->i|_->0];
                body = TArr (v, TArr (v, t_bool)) });
      "<",   { vars = [];                  body = TArr (t_int, TArr (t_int, t_bool)) };
      "not", { vars = [];                  body = TArr (t_bool, t_bool) };
      "fst", (let i = match av with TVar{contents=Generic i}->i|_->0 in
              { vars = [i]; body = TArr (TTup [av; a ()], av) });
    ]
  in
  List.fold_left (fun e (k, s) -> Env.add k s e) Env.empty entries

(* ------------------------------------------------------------------ *)
(* Algorithm W                                                         *)
(* ------------------------------------------------------------------ *)

let rec infer (env : env) (e : expr) : ty =
  match e with
  | ELit (LInt _, _)    -> t_int
  | ELit (LBool _, _)   -> t_bool
  | ELit (LString _, _) -> t_string
  | ELit (LUnit, _)     -> t_unit

  | EVar (x, p) ->
      (match Env.find_opt x env with
       | Some s -> instantiate s
       | None   -> Unify.error "unbound variable %s at line %d" x p.line)

  | EFun (pat, body, _) ->
      let arg = fresh_var () in
      let env' = bind_pat env pat arg in
      let res = infer env' body in
      TArr (arg, res)

  | EApp (f, x, _) ->
      let tf = infer env f in
      let tx = infer env x in
      let tr = fresh_var () in
      Unify.unify tf (TArr (tx, tr));
      tr

  | ELet (recursive, pat, rhs, body, _) ->
      enter_level ();
      let trhs =
        if recursive then
          (* For [let rec f = e1 in e2] we put a placeholder for [f] in the
             environment so [e1] can refer to itself.  Only [PVar] is
             supported on the LHS of a recursive binding. *)
          let name = match pat with
            | PVar x -> x
            | _ -> Unify.error "let rec must bind a single variable"
          in
          let placeholder = fresh_var () in
          let env_rec = Env.add name (mono placeholder) env in
          let t = infer env_rec rhs in
          Unify.unify placeholder t;
          t
        else
          infer env rhs
      in
      leave_level ();
      let scheme =
        if Ast.is_value rhs then generalize trhs
        else dont_generalize trhs
      in
      let env' =
        match pat with
        | PVar x -> Env.add x scheme env
        | _      -> bind_pat env pat trhs
      in
      infer env' body

  | EIf (c, a, b, _) ->
      let tc = infer env c in
      Unify.unify tc t_bool;
      let ta = infer env a in
      let tb = infer env b in
      Unify.unify ta tb;
      ta

  | ETup (es, _) -> TTup (List.map (infer env) es)

  | ERecord (fs, _) ->
      TRec (List.map (fun (k, e) -> (k, infer env e)) fs)

  | EField (e, k, _) ->
      let te = infer env e in
      let tv = fresh_var () in
      (* We cheat slightly: we expect the record to have AT LEAST the field
         we are projecting.  Full row polymorphism is left for a follow-up. *)
      Unify.unify te (TRec [(k, tv)]);
      tv

  | ERef (e, _) ->
      let t = infer env e in
      t_ref t

  | EDeref (e, _) ->
      let t = infer env e in
      let tv = fresh_var () in
      Unify.unify t (t_ref tv);
      tv

  | EAssign (l, r, _) ->
      let tl = infer env l in
      let tr = infer env r in
      Unify.unify tl (t_ref tr);
      t_unit

  | ESeq (a, b, _) ->
      let _ = infer env a in
      infer env b

  | EAnnot (e, t, _) ->
      let te = infer env e in
      Unify.unify te t;
      te

(** Top-level entry point.  Generalises the resulting type so that the user
    sees a closed scheme. *)
let infer_top (e : expr) : scheme =
  let t = infer initial_env e in
  generalize t
