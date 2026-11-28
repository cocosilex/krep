(lang dune 3.25)

(name krep)

(generate_opam_files true)

(source
 (github cocosilex/krep))

(authors "cocosilex, Kamagyu")

(maintainers "cocosilex, Kamagyu")

(license MIT)

(package
 (name krep)
 (synopsis "Ocaml command-line search tool")
 (depends ocaml dune cmdliner))
