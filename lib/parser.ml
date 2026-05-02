(** Recursive-descent parser for the surface language.

    Operator precedence (lowest to highest):

      ;            (sequence)            right-assoc
      :=           (assign)              right-assoc
      < =          (comparison)          left-assoc, non-chaining
      + -          (additive)            left-assoc
      * /          (multiplicative)      left-assoc
      application                        left-assoc, no symbol
      .field   !e   ref e                postfix / prefix unary

    The parser produces an [Ast.expr] from a token list. *)

open Ast
open Lexer

exception Parse_error of string * Ast.pos

type st = { mutable toks : lexed list }

let peek p =
  match p.toks with
  | [] -> { tok = T_EOF; pos = dummy_pos }
  | t :: _ -> t

let bump p =
  match p.toks with
  | [] -> ()
  | _ :: r -> p.toks <- r

let expect p t =
  let l = peek p in
  if l.tok = t then bump p
  else raise (Parse_error
                (Printf.sprintf "expected token", l.pos))

let make toks = { toks }

(* helpers ----------------------------------------------------------- *)

let prec_of = function
  | T_OP "*" | T_OP "/" -> 5
  | T_OP "+" | T_OP "-" -> 4
  | T_OP "<" -> 3
  | T_EQ     -> 3
  | T_ASSIGN -> 2
  | _ -> -1

let is_binop t = prec_of t >= 0

(* parsing ----------------------------------------------------------- *)

let rec parse_expr p = parse_seq p

and parse_seq p =
  let lhs = parse_binop p 0 in
  match (peek p).tok with
  | T_SEMI ->
      let pos = (peek p).pos in
      bump p;
      let rhs = parse_seq p in
      ESeq (lhs, rhs, pos)
  | _ -> lhs

and parse_binop p min_prec =
  let lhs = ref (parse_app p) in
  let continue = ref true in
  while !continue do
    let l = peek p in
    let pr = prec_of l.tok in
    if pr >= min_prec && is_binop l.tok then begin
      let op_tok = l.tok in
      bump p;
      let rhs = parse_binop p (pr + 1) in
      let pos = l.pos in
      lhs := (match op_tok with
        | T_ASSIGN -> EAssign (!lhs, rhs, pos)
        | T_OP s   -> EApp (EApp (EVar (s, pos), !lhs, pos), rhs, pos)
        | T_EQ     -> EApp (EApp (EVar ("=", pos), !lhs, pos), rhs, pos)
        | _        -> assert false)
    end else continue := false
  done;
  !lhs

and parse_app p =
  let head = parse_unary p in
  let rec go acc =
    match (peek p).tok with
    | T_LPAREN | T_INT _ | T_STRING _ | T_IDENT _
    | T_TRUE | T_FALSE | T_LBRACE ->
        let arg = parse_unary p in
        go (EApp (acc, arg, pos_of acc))
    | _ -> acc
  in
  go head

and parse_unary p =
  let l = peek p in
  match l.tok with
  | T_BANG -> bump p; let e = parse_unary p in EDeref (e, l.pos)
  | T_REF  -> bump p; let e = parse_unary p in ERef (e, l.pos)
  | _ -> parse_postfix p

and parse_postfix p =
  let e = ref (parse_atom p) in
  let continue = ref true in
  while !continue do
    match (peek p).tok with
    | T_DOT ->
        let dpos = (peek p).pos in
        bump p;
        (match (peek p).tok with
         | T_IDENT k -> bump p; e := EField (!e, k, dpos)
         | _ -> raise (Parse_error ("expected field name", dpos)))
    | _ -> continue := false
  done;
  !e

and parse_atom p =
  let l = peek p in
  match l.tok with
  | T_INT n    -> bump p; ELit (LInt n, l.pos)
  | T_STRING s -> bump p; ELit (LString s, l.pos)
  | T_TRUE     -> bump p; ELit (LBool true, l.pos)
  | T_FALSE    -> bump p; ELit (LBool false, l.pos)
  | T_IDENT x  -> bump p; EVar (x, l.pos)
  | T_LPAREN   ->
      bump p;
      (match (peek p).tok with
       | T_RPAREN -> bump p; ELit (LUnit, l.pos)
       | _ ->
           let e = parse_expr p in
           (match (peek p).tok with
            | T_COMMA ->
                let rec collect acc =
                  match (peek p).tok with
                  | T_COMMA -> bump p; let n = parse_expr p in collect (n :: acc)
                  | _ -> List.rev acc
                in
                let es = collect [e] in
                expect p T_RPAREN;
                ETup (es, l.pos)
            | _ ->
                expect p T_RPAREN;
                e))
  | T_LBRACE ->
      bump p;
      let rec fields acc =
        match (peek p).tok with
        | T_RBRACE -> bump p; List.rev acc
        | T_IDENT k ->
            bump p;
            expect p T_EQ;
            let v = parse_expr p in
            (match (peek p).tok with
             | T_SEMI -> bump p; fields ((k, v) :: acc)
             | T_RBRACE -> bump p; List.rev ((k, v) :: acc)
             | _ -> raise (Parse_error ("expected ; or }", (peek p).pos)))
        | _ -> raise (Parse_error ("expected field", (peek p).pos))
      in
      ERecord (fields [], l.pos)
  | T_FUN ->
      bump p;
      let pat = parse_pat p in
      expect p T_ARROW;
      let body = parse_expr p in
      EFun (pat, body, l.pos)
  | T_IF ->
      bump p;
      let c = parse_expr p in
      expect p T_THEN;
      let a = parse_expr p in
      expect p T_ELSE;
      let b = parse_expr p in
      EIf (c, a, b, l.pos)
  | T_LET ->
      bump p;
      let rec_flag =
        if (peek p).tok = T_REC then (bump p; true) else false
      in
      let pat = parse_pat p in
      expect p T_EQ;
      let rhs = parse_expr p in
      expect p T_IN;
      let body = parse_expr p in
      ELet (rec_flag, pat, rhs, body, l.pos)
  | _ ->
      raise (Parse_error
        (Printf.sprintf "unexpected token in atom", l.pos))

and parse_pat p =
  let l = peek p in
  match l.tok with
  | T_IDENT x -> bump p; PVar x
  | T_LPAREN  ->
      bump p;
      (match (peek p).tok with
       | T_RPAREN -> bump p; PWild
       | _ ->
           let p1 = parse_pat p in
           (match (peek p).tok with
            | T_COMMA ->
                let rec collect acc =
                  match (peek p).tok with
                  | T_COMMA -> bump p; let n = parse_pat p in collect (n :: acc)
                  | _ -> List.rev acc
                in
                let ps = collect [p1] in
                expect p T_RPAREN;
                PTup ps
            | _ -> expect p T_RPAREN; p1))
  | _ -> raise (Parse_error ("expected pattern", l.pos))

let parse_string src =
  let toks = tokenize src in
  let p = make toks in
  let e = parse_expr p in
  if (peek p).tok <> T_EOF then
    raise (Parse_error ("trailing tokens", (peek p).pos));
  e
