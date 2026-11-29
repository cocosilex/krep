# krep
krep is a grep like tool implemented in OCaml using Glushkov automatons.

## Build & Install
Deps :
- `ocaml` (opam)
- `dune`
- `cmdliner`

To install deps use `opam install . --deps-only`

### Install 
Run `dune build && dune install` (it builds and install the project) then you can use the package by running `krep`.

### Build (dev)
Run `dune build`, you can then run it with `./_build/default/bin/main.exe`.

### Testing
You can run implemented test by using `dune test`.

## regex
All regexes use postfix operators.

Here is a list of the authorized operators :
- Concatenation with `@`
- Or with `|`
- Kleene star with `*`
- Optional with `?` (appear 0 or 1 times)
- Any letter with `.`
