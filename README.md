# typhon

A small Hindley–Milner type inference engine for a mini-ML language, written in
OCaml. Supports let-polymorphism via level-based generalization (Rémy/Kiselyov
style), tuples, records, sum types via tagged variants, references, and
recursive bindings.

## Features

- Algorithm W with mutable type variables and union-find compression.
- O(1) generalization through generalization levels — no scan of the
  environment at `let`.
- Soundness in the presence of mutable references via the value restriction.
- Friendly error messages with source locations.
- Pretty printer with shared variable naming.
- Small parser for the surface language (recursive descent, no external deps).

## Surface syntax

```
let id = fun x -> x in
let r  = ref 0 in
let _  = r := 1 in
(id 1, id true)
```

## Building

```
dune build
dune runtest
```

## Library layout

| Module    | Purpose                                        |
|-----------|------------------------------------------------|
| `Lexer`   | Hand-rolled lexer, position tracking.          |
| `Parser`  | Pratt-style recursive descent.                 |
| `Types`   | Type representation, levels, union-find cells. |
| `Unify`   | First-order unification with occurs check.     |
| `Infer`   | Algorithm W, generalization, instantiation.    |
| `Pretty`  | Pretty printers for types and AST.             |

## License

MIT
