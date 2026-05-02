open Typhon

let infer_str src =
  let e = Parser.parse_string src in
  Pretty.show_scheme (Infer.infer_top e)

let cases = [
  "let id = fun x -> x in id",          "forall 'a. 'a -> 'a";
  "let id = fun x -> x in id 1",        "int";
  "fun x -> x + 1",                     "int -> int";
  "let k = fun x -> fun y -> x in k",   "forall 'a 'b. 'a -> 'b -> 'a";
  "if true then 1 else 2",              "int";
  "let r = ref 0 in !r",                "int";
  "(fun x -> x) (fun y -> y)",          "forall 'a. 'a -> 'a";
]

let () =
  List.iter (fun (src, expected) ->
    let got = try infer_str src with e -> Printexc.to_string e in
    Printf.printf "  %-40s  =>  %s\n" src got;
    if got <> expected then
      Printf.printf "    expected: %s\n" expected
  ) cases
