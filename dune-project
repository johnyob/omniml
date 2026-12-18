(lang dune 3.10)

(using menhir 2.1)

(name omniml)

(source
 (github johnyob/omniml))

(authors "Alistair O'Brien")

(maintainers "ajo41@cam.ac.uk")

(license GPL-3.0-only)

(generate_opam_files true)

(package
 (name omniml)
 (depends ocaml dune core core_unix ppx_jane ppx_log fmt menhir grace ppx_quick_test base_quickcheck))

