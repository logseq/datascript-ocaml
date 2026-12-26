(lang dune 3.17)
(using melange 0.1)

(name datascript_ocaml)

(package
 (name datascript_ocaml)
 (depends
  (ocaml (>= 5.1.1))
  melange
  (odoc :with-doc)))

(package
 (name datascript-ocaml-native)
 (depends
  (ocaml (>= 5.1.1))
  (datascript_ocaml (= :version))
  sqlite3
  lmdb
  (melange-transit-native (= 0.1.2))
  yojson))

(package
 (name datascript-ocaml-jsoo)
 (depends
  (ocaml (>= 5.1.1))
  (datascript_ocaml (= :version))
  js_of_ocaml))

(package
 (name datascript-ocaml-melange)
 (depends
  (ocaml (>= 5.1.1))
  (datascript_ocaml (= :version))
  melange
  (melange-transit-melange (= 0.1.2))))

