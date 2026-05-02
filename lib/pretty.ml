(** Pretty printing of types and AST.  Re-uses a single name supply per call
    so that identical generic variables print as the same letter. *)

open Types

let buf_add b s = Buffer.add_string b s

(** Generate a-z, then aa, ab, ... for fresh names. *)
let name_of_index i =
  let rec go acc i =
    let c = Char.chr (Char.code 'a' + (i mod 26)) in
    let s = String.make 1 c in
    if i < 26 then s ^ acc else go (s ^ acc) (i / 26 - 1)
  in
  go "" i

let show_ty t =
  let names = Hashtbl.create 8 in
  let counter = ref 0 in
  let name_for id =
    match Hashtbl.find_opt names id with
    | Some n -> n
    | None ->
        let n = "'" ^ name_of_index !counter in
        incr counter;
        Hashtbl.add names id n;
        n
  in
  let b = Buffer.create 32 in
  let rec go prec t =
    match repr t with
    | TCon s -> buf_add b s
    | TVar { contents = Unbound (id, _) } -> buf_add b (name_for id)
    | TVar { contents = Generic id }      -> buf_add b (name_for id)
    | TVar { contents = Link _ } -> assert false
    | TArr (a, r) ->
        if prec > 0 then buf_add b "(";
        go 1 a;
        buf_add b " -> ";
        go 0 r;
        if prec > 0 then buf_add b ")"
    | TTup ts ->
        buf_add b "(";
        List.iteri (fun i t ->
          if i > 0 then buf_add b " * ";
          go 2 t) ts;
        buf_add b ")"
    | TApp (n, [t]) ->
        go 2 t; buf_add b " "; buf_add b n
    | TApp (n, ts) ->
        buf_add b "(";
        List.iteri (fun i t ->
          if i > 0 then buf_add b ", "; go 0 t) ts;
        buf_add b ") "; buf_add b n
    | TRec fs ->
        buf_add b "{";
        List.iteri (fun i (k, t) ->
          if i > 0 then buf_add b "; ";
          buf_add b k; buf_add b " : "; go 0 t) fs;
        buf_add b "}"
  in
  go 0 t;
  Buffer.contents b

let show_scheme { vars; body } =
  match vars with
  | [] -> show_ty body
  | _  ->
      let prefix =
        String.concat " "
          (List.map (fun id -> "'" ^ name_of_index id) vars)
      in
      "forall " ^ prefix ^ ". " ^ show_ty body
