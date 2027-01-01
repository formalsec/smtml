(lang dune 3.20)

(using menhir 2.1)

(using mdx 0.2)

(using dune_site 0.1)

(name smtml)

(version 0.33.0)

(generate_opam_files true)

(implicit_transitive_deps false-if-hidden-includes-supported)

(source (github formalsec/smtml))

(license "MIT")

(authors
 "João Pereira <joaomhmpereira@tecnico.ulisboa.pt>"
 "Filipe Marques <filipe.s.marques@tecnico.ulisboa.pt>"
 "Hichem Rami Ait El Hara <hra@ocamlpro.com>"
 "redianthus <redopam@pm.me>"
 "Arthur Carcano <arthur.carcano@ocamlpro.com>"
 "Pierre Chambart <pierre.chambart@ocamlpro.com>"
 "José Fragoso Santos <jose.fragoso@tecnico.ulisboa.pt>")

(maintainers "Filipe Marques <filipe.s.marques@tecnico.ulisboa.pt>")

(maintenance_intent
  "(latest).(latest).(any)"
  "(latest).(latest-1).(latest)"
  "(latest).(latest-2).(latest)"
  "(latest).(latest-3).(latest)"
  "(latest).(latest-4).(latest)")

(documentation "https://formalsec.github.io/smtml/smtml/index.html")

(package
 (name smtml)
 (synopsis "An SMT solver frontend for OCaml")
 (description
  "Smt.ml is an SMT solver frontend for OCaml that simplifies integration with various solvers through a consistent interface. Its parametric encoding facilitates the easy addition of new solver backends, while optimisations like formula simplification, result caching, and detailed error feedback enhance performance and usability.")
 ; Optional solver dependencies
 ; Change here sould be mirrored in "conflicts"
 (depopts alt-ergo-lib bitwuzla-cxx colibri2 cvc5 minisat z3)
 (conflicts
  (alt-ergo-lib
   (< "2.7.0"))
  (bitwuzla-cxx
   (< "0.6.0"))
  (colibri2
   (< "0.7.1"))
  (colibrilib
   (< "0.7.1"))
  (cvc5
   (< "1.4.1"))
  (z3
   (< "5.0.0")))
 (depends
  bos
  (cmdliner
   (>= "1.3.0"))
  dune
  (dune-build-info
   (>= "3.20"))
  (dune-site
   (>= "3.20"))
  (dolmen
   (and
    (>= "0.11")
    (< "0.12")))
  (dolmen_type
   (and
    (>= "0.11")
    (< "0.12")))
  (dolmen_model
   (and
    (>= "0.11")
    (< "0.12")))
  (fmt
   (>= "0.8.7"))
  fpath
  farith
  (hc
   (>= "0.5"))
  (menhir
   (and
    :build
    (>= "20220210")))
  (ocaml
   (>= "4.14.0"))
  ocaml_intrinsics
  ppx_deriving
  ppx_enumerate
  (prelude
   (>= "0.5"))
  (scfg
   (>= "0.5"))
  (mtime
   (>= "2.0.0"))
  (yojson
   (>= "1.6.0"))
  (zarith
   (>= "1.5"))
  ;; Doc dependencies
  (odoc :with-doc)
  (sherlodoc :with-doc)
  ;; Test dependencies
  (afl-persistent :with-test)
  (alcotest
   (and
    (>= "1.7")
    :with-test))
  (bisect_ppx
   (and
    :with-dev-setup
    (>= "2.5.0")))
  ;; Dev dependencies
  (ocamlformat
    (and
      (>= "0.30.0")
      :with-dev-setup))
  (ocaml-lsp-server :with-dev-setup)
  (benchpress
   (and
    :with-dev-setup
    (= "dev")))
  (cohttp :with-dev-setup)
  (cohttp-lwt-unix :with-dev-setup)
  (extunix :with-dev-setup)
  (dune-glob :with-dev-setup)
  (lwt :with-dev-setup)
  (mdx :with-test)
  (re :with-dev-setup)
  (sexplib :with-dev-setup)
  (tls-lwt :with-dev-setup))
 (sites (share data)))
