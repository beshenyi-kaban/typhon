(** Surface-level AST for the mini-ML language.

    Source positions are kept on every node so that the type-checker can
    point at the offending expression in error messages. *)

type pos = { line : int; col : int; off : int }

let dummy_pos = { line = 0; col = 0; off = 0 }

type lit =
  | LInt of int
  | LBool of bool
  | LString of string
  | LUnit

type pat =
  | PVar  of string
  | PWild
  | PTup  of pat list

type expr =
  | EVar    of string * pos
  | ELit    of lit * pos
  | EFun    of pat * expr * pos
  | EApp    of expr * expr * pos
  | ELet    of bool * pat * expr * expr * pos   (* recursive flag *)
  | EIf     of expr * expr * expr * pos
  | ETup    of expr list * pos
  | ERecord of (string * expr) list * pos
  | EField  of expr * string * pos
  | ERef    of expr * pos
  | EDeref  of expr * pos
  | EAssign of expr * expr * pos
  | ESeq    of expr * expr * pos
  | EAnnot  of expr * Types.ty * pos

let pos_of = function
  | EVar (_, p) | ELit (_, p) | EFun (_, _, p) | EApp (_, _, p)
  | ELet (_, _, _, _, p) | EIf (_, _, _, p) | ETup (_, p)
  | ERecord (_, p) | EField (_, _, p) | ERef (_, p) | EDeref (_, p)
  | EAssign (_, _, p) | ESeq (_, _, p) | EAnnot (_, _, p) -> p

(** Returns [true] if [e] is a syntactic value, in the sense of the value
    restriction.  Functions, literals and tuples of values are values;
    applications, references and dereferences are not. *)
let rec is_value = function
  | ELit _ | EFun _ | EVar _ -> true
  | ETup (es, _) -> List.for_all is_value es
  | ERecord (fs, _) -> List.for_all (fun (_, e) -> is_value e) fs
  | EAnnot (e, _, _) -> is_value e
  | _ -> false
