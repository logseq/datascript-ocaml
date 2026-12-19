(lang dune 3.17)
(using melange 0.1)

(name datascript_ocaml)
(generate_opam_files true)

(license MIT)
(maintainers "rcmerci")
(authors "rcmerci")

(package
 (name datascript_ocaml)
 (synopsis "An OCaml 5 rewrite of DataScript")
 (description "A OCaml 5 rewrite of DataScript.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (persistent_sorted_set_ocaml (= dev))
  (melange (= 7.0.1-55))
  (odoc :with-doc)))

(package
 (name datascript-ocaml-native)
 (synopsis "Native OCaml implementation for DataScript OCaml")
 (description "Native OCaml implementation package for the DataScript OCaml virtual library.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (datascript_ocaml (= :version))
  (persistent_sorted_set_ocaml (= dev))
  sqlite3
  (melange-transit-native (= 0.1.2))
  yojson))

(package
 (name datascript-ocaml-jsoo)
 (synopsis "js_of_ocaml implementation for DataScript OCaml")
 (description "js_of_ocaml implementation package for the DataScript OCaml virtual library.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (datascript_ocaml (= :version))
  (js_of_ocaml (= 6.5.0))
  (js_of_ocaml-compiler (= 6.5.0))))

(package
 (name datascript-ocaml-melange)
 (synopsis "Melange implementation for DataScript OCaml")
 (description "Melange implementation package for the DataScript OCaml virtual library.")
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (datascript_ocaml (= :version))
  (persistent_sorted_set_ocaml (= dev))
  (melange (= 7.0.1-55))
  (melange-transit-melange (= 0.1.2))))
