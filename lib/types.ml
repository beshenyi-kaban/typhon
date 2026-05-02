(** Type representation.

    Type variables are mutable cells.  Every variable carries a generalization
    [level]: variables introduced at level [n] may be generalized only when we
    leave a [let] binder at level [n].  This is the standard
    Rémy/Kiselyov-style trick that avoids walking the environment at every
    [let].

    The implementation invariant is:

      forall t, level t <= current_level

    where [level t] is the minimum level of any free metavariable inside [t].
    The function [adjust_levels] below restores this invariant on the fly
    during unification. *)

type level = int

type ty =
  | TVar   of tv ref
  | TCon   of string
  | TArr   of ty * ty
  | TTup   of ty list
  | TRec   of (string * ty) list
  | TApp   of string * ty list      (* e.g. [int list] => TApp("list", [TCon "int"]) *)

and tv =
  | Unbound of int * level          (* unique id, level *)
  | Link    of ty
  | Generic of int                  (* unique id *)

(* ------------------------------------------------------------------ *)
(* Fresh-variable bookkeeping                                          *)
(* ------------------------------------------------------------------ *)

let current_level = ref 0
let enter_level () = incr current_level
let leave_level () = decr current_level

let next_id = ref 0
let gensym () = let n = !next_id in incr next_id; n

(** Fresh unbound variable at the current level. *)
let fresh_var () =
  TVar (ref (Unbound (gensym (), !current_level)))

(** Fresh generic (rigid) variable.  Used when instantiating a scheme. *)
let fresh_generic () =
  TVar (ref (Generic (gensym ())))

(* ------------------------------------------------------------------ *)
(* Path compression                                                    *)
(* ------------------------------------------------------------------ *)

(** Follow [Link] chains and compress the path.  Returns the canonical
    representative of [t]. *)
let rec repr = function
  | TVar ({ contents = Link t } as r) ->
      let t' = repr t in
      r := Link t';
      t'
  | t -> t

(* ------------------------------------------------------------------ *)
(* Type schemes                                                        *)
(* ------------------------------------------------------------------ *)

(** A type scheme [forall a1...an. t].  The quantified variables are
    represented by their unique ids, and they appear inside [body] as
    [Generic id] cells. *)
type scheme = { vars : int list; body : ty }

let mono t = { vars = []; body = t }

(* ------------------------------------------------------------------ *)
(* Built-in constants                                                  *)
(* ------------------------------------------------------------------ *)

let t_int    = TCon "int"
let t_bool   = TCon "bool"
let t_string = TCon "string"
let t_unit   = TCon "unit"

let t_ref t  = TApp ("ref", [t])
let t_list t = TApp ("list", [t])
