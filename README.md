# krep
grep like tool implemented in OCaml using Glushkov automatons.

## Install
Run `dune install` then you can use the package by running `krep`.

## Build (dev)
Run `dune build`, you can then run it with `./_build/default/bin/main.exe`.

## regex
All regex use postfix operators.

Here is a list of the authorized operators :
- Concatenation with `@`
- Or with `|`
- Kleene star with `*`
- Optional with `?` (appear 0 or 1 times)
- Any letter with `.`
