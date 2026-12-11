# language-implementations

[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](LICENSE)

Small language implementations in OCaml. The garbage collector simulator has its own repo: [gc-simulator](https://github.com/iwang-1/gc-simulator).

| Directory | What it is |
|---|---|
| `smallc-interpreter` | Recursive-descent parser and evaluator for a small C-like language (ints, bools, scoped variables, if/while, type and division errors) |
| `while-language-frontend` | Lexer (ocamllex), grammar (menhir) and semantic analysis for a small imperative language with `read`, `print`, `if` and `while` |
| `regex-nfa` | NFA operations: epsilon closure, move, acceptance and subset-construction helpers |
| `record-queries` | Record filtering with a condition language (`And`, `Or`, `Not`, `If`) and a tree-backed store |

These are the implementation files only. Support modules, the AST, build files and tests are not included, so the OCaml directories are for reading rather than building.
