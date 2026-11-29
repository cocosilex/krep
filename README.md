# krep
krep is a grep like tool implemented in OCaml using Glushkov automatons.

## Build & Install
Deps :
- `ocaml` (opam)
- `dune`
- `cmdliner`

To install deps use `opam install . --deps-only`

### Install 
Run `dune build --profile release && dune install` (it builds and install the project) then you can use the package by running `krep`.

### Build (dev)
Run `dune build`, you can then run it with `./_build/default/bin/main.exe`.

### Testing
You can run implemented test by using `dune test`.

## Writing regexes
Regex use infix notation by default, you can switch to reverse polish notation with `--rpn`.

You can escape special symbols by writing `\<symbol>`, pay attention to bash interpretation if using double quotes.

Here is a list of the authorized operators :
- Concatenation with `@`
- Or with `|`
- Kleene star with `*`
- Optional with `?` (appear 0 or 1 times)
- Any letter with `.`
- One or more time with `+`
