(** CLI driver: reads a program from stdin (or a file given on argv),
    parses it, infers its type and prints the inferred scheme. *)

open Typhon

let read_file path =
  let ic = open_in path in
  let n  = in_channel_length ic in
  let s  = really_input_string ic n in
  close_in ic;
  s

let read_stdin () =
  let b = Buffer.create 1024 in
  try
    while true do Buffer.add_channel b stdin 4096 done;
    assert false
  with End_of_file -> Buffer.contents b

let () =
  let src =
    match Array.to_list Sys.argv with
    | _ :: path :: _ -> read_file path
    | _              -> read_stdin ()
  in
  try
    let e = Parser.parse_string src in
    let s = Infer.infer_top e in
    print_endline (Pretty.show_scheme s)
  with
  | Parser.Parse_error (msg, p) ->
      Printf.eprintf "parse error at %d:%d: %s\n" p.line p.col msg;
      exit 1
  | Lexer.Lex_error (msg, p) ->
      Printf.eprintf "lex error at %d:%d: %s\n" p.line p.col msg;
      exit 1
  | Unify.Type_error msg ->
      Printf.eprintf "type error: %s\n" msg;
      exit 1
