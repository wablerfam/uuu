(lang dune 3.25)

(name uuu)

; Generates uuu.opam. make setup has opam install these dependencies
(generate_opam_files true)

(version 0.1.0)

(authors wablerfam)

(maintainers wablerfam)

(license ISC)

(source
 (github wablerfam/uuu))

(package
 (name uuu)
 (synopsis "SPA library using Eio and effects")
 (depends
  brr
  eio
  eio_brr
  js_of_ocaml-compiler
  (ocaml
   (>= 5.5))
  (cohttp-eio :with-dev-setup)
  (qcheck-stm
   (and
    :with-dev-setup
    (>= 0.10)))
  (eio_main :with-dev-setup)
  (ocaml-lsp-server :with-dev-setup)
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.30.0)))))
