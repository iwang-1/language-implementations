# language-implementations

Small language and runtime implementations in OCaml and Rust.

| Directory | What it is |
|---|---|
| `smallc-interpreter` | Recursive-descent parser and evaluator for a small C-like language (ints, bools, scoped variables, if/while, type and division errors) |
| `while-language-frontend` | Lexer (ocamllex), grammar (menhir) and semantic analysis for a small imperative language with `read`, `print`, `if` and `while` |
| `regex-nfa` | NFA operations: epsilon closure, move, acceptance and subset-construction helpers |
| `record-queries` | Record filtering with a condition language (`And`, `Or`, `Not`, `If`) and a tree-backed store |
| `gc-simulator` | Rust simulator for reference counting, mark-and-sweep and stop-and-copy garbage collection driven by text commands |

These are the implementation files only. Support modules, the AST, build files and tests are not included, so the OCaml directories are for reading rather than building. `gc-simulator` has a `Cargo.toml` and builds with `cargo check`.
