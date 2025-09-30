(lang dune 3.8)

(using melange 0.1)

(generate_opam_files true)

(package
 (license MIT)
 (homepage "tbd")
 (bug_reports "tbd")
 (authors "Andrew Baine")
 (maintainers "Andrew Baine")
 (synopsis "Dual N-Back")
 (name dual_n_back)
 (depends
  dune
  melange
  melange-webapi
  reason-react
  (ocaml
   (>= 5.3.0))
  merlin
  (ocaml-lsp-server :with-dev-setup)
  (ocamlformat :with-dev-setup)))
