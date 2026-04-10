(lang dune 3.0)
(name rox)
(using menhir 2.1)

(generate_opam_files true)

(source (github lpw25/rox))
(license MIT)
(authors "Leo White")
(maintainers "leo@lpw25.net")

(package
 (name rox)
 (synopsis "Type-checker for Rox ML language")
 (description "A toy ML language with Hindley-Milner type inference for experimenting with refinement types")
 (depends
  (ocaml (>= 4.14))
  (dune (>= 3.0))
  (menhir (>= 20220210))
  (bisect_ppx (and :with-test (>= "2.5.0")))
  (ppx_expect :with-test)
  (ppx_inline_test :with-test)
  (ppx_sexp_conv (>= v0.15))
  (ppx_compare (>= v0.15))
  (sexplib (>= v0.15))
  (ocamlformat (and :with-dev-setup (= 0.26.2)))))
