(** Hand-written lexer for the surface language.

    Tracks 1-based line and column numbers.  Whitespace and line comments
    starting with [#] are skipped silently. *)

type token =
  | T_LET
  | T_REC
  | T_IN
  | T_FUN
  | T_ARROW
  | T_IF
  | T_THEN
  | T_ELSE
  | T_TRUE
  | T_FALSE
  | T_REF
  | T_BANG
  | T_ASSIGN          (* := *)
  | T_EQ              (* =  *)
  | T_DOT
  | T_COMMA
  | T_SEMI
  | T_COLON
  | T_LPAREN
  | T_RPAREN
  | T_LBRACE
  | T_RBRACE
  | T_INT of int
  | T_STRING of string
  | T_IDENT of string
  | T_OP of string
  | T_EOF

type lexed = { tok : token; pos : Ast.pos }

exception Lex_error of string * Ast.pos

let is_digit c = c >= '0' && c <= '9'
let is_alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_alnum c = is_alpha c || is_digit c

let keywords = [
  "let",   T_LET;
  "rec",   T_REC;
  "in",    T_IN;
  "fun",   T_FUN;
  "if",    T_IF;
  "then",  T_THEN;
  "else",  T_ELSE;
  "true",  T_TRUE;
  "false", T_FALSE;
  "ref",   T_REF;
]

type state = {
  src : string;
  mutable off : int;
  mutable line : int;
  mutable col : int;
}

let make src = { src; off = 0; line = 1; col = 1 }

let peek s =
  if s.off >= String.length s.src then None
  else Some s.src.[s.off]

let peek2 s =
  if s.off + 1 >= String.length s.src then None
  else Some s.src.[s.off + 1]

let advance s =
  let c = s.src.[s.off] in
  s.off <- s.off + 1;
  if c = '\n' then begin s.line <- s.line + 1; s.col <- 1 end
  else s.col <- s.col + 1

let pos_of s : Ast.pos = { line = s.line; col = s.col; off = s.off }

let rec skip_ws s =
  match peek s with
  | Some (' ' | '\t' | '\r' | '\n') -> advance s; skip_ws s
  | Some '#' ->
      while peek s <> None && peek s <> Some '\n' do advance s done;
      skip_ws s
  | _ -> ()

let read_while s pred =
  let start = s.off in
  while peek s <> None && pred (Option.get (peek s)) do advance s done;
  String.sub s.src start (s.off - start)

let read_string s =
  let p = pos_of s in
  advance s;  (* opening quote *)
  let b = Buffer.create 16 in
  let rec go () =
    match peek s with
    | None -> raise (Lex_error ("unterminated string", p))
    | Some '"' -> advance s
    | Some '\\' ->
        advance s;
        (match peek s with
         | Some 'n'  -> Buffer.add_char b '\n'; advance s; go ()
         | Some 't'  -> Buffer.add_char b '\t'; advance s; go ()
         | Some '"'  -> Buffer.add_char b '"';  advance s; go ()
         | Some '\\' -> Buffer.add_char b '\\'; advance s; go ()
         | Some c    -> Buffer.add_char b c;    advance s; go ()
         | None      -> raise (Lex_error ("dangling backslash", p)))
    | Some c -> Buffer.add_char b c; advance s; go ()
  in
  go ();
  Buffer.contents b

let is_op_char c = String.contains "+-*/<>%^&|" c

let next s : lexed =
  skip_ws s;
  let p = pos_of s in
  match peek s with
  | None -> { tok = T_EOF; pos = p }
  | Some c when is_digit c ->
      let n = read_while s is_digit in
      { tok = T_INT (int_of_string n); pos = p }
  | Some c when is_alpha c ->
      let id = read_while s is_alnum in
      let tok =
        try List.assoc id keywords
        with Not_found -> T_IDENT id
      in
      { tok; pos = p }
  | Some '"' -> { tok = T_STRING (read_string s); pos = p }
  | Some '(' -> advance s; { tok = T_LPAREN; pos = p }
  | Some ')' -> advance s; { tok = T_RPAREN; pos = p }
  | Some '{' -> advance s; { tok = T_LBRACE; pos = p }
  | Some '}' -> advance s; { tok = T_RBRACE; pos = p }
  | Some ',' -> advance s; { tok = T_COMMA;  pos = p }
  | Some ';' -> advance s; { tok = T_SEMI;   pos = p }
  | Some ':' ->
      advance s;
      (match peek s with
       | Some '=' -> advance s; { tok = T_ASSIGN; pos = p }
       | _        -> { tok = T_COLON; pos = p })
  | Some '.' -> advance s; { tok = T_DOT; pos = p }
  | Some '!' -> advance s; { tok = T_BANG; pos = p }
  | Some '=' -> advance s; { tok = T_EQ; pos = p }
  | Some '-' when peek2 s = Some '>' ->
      advance s; advance s; { tok = T_ARROW; pos = p }
  | Some c when is_op_char c ->
      let s' = read_while s is_op_char in
      { tok = T_OP s'; pos = p }
  | Some c -> raise (Lex_error (Printf.sprintf "unexpected character %C" c, p))

let tokenize src =
  let st = make src in
  let rec go acc =
    let l = next st in
    if l.tok = T_EOF then List.rev (l :: acc) else go (l :: acc)
  in
  go []
