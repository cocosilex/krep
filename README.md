# krep
grep like tool implemented in OCaml using Glushkov automatons.

## Install
Run `dune install` then you can use the package by running `krep`.

## Build 
Run `dune exec ./bin/main.ml`.

## regex
All regex use postfix operators.

Here is a list of the authorized operators :
- Concatenation with `@`
- Or with `|`
- Kleene star with `*`
- Optional with `?` (appear 0 or 1 times)
- Any letter with `.`
