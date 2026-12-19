(lang dune 3.16)

(using melange 0.1)

(name melange-transit)
(version 0.1.2)

(generate_opam_files true)

(package
 (name melange-transit-core)
 (synopsis "Platform-independent Transit JSON types and helpers")
 (description
  "melange-transit-core provides shared Transit JSON types and helpers.")
 (maintainers "rcmerci <rcmerci@gmail.com>")
 (authors "rcmerci")
 (license MIT)
 (homepage "https://github.com/RCmerci/melange-transit")
 (bug_reports "https://github.com/RCmerci/melange-transit/issues")
 (source (github RCmerci/melange-transit))
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))))

(package
 (name melange-transit-melange)
 (synopsis "Transit JSON reader and writer for Melange")
 (description "melange-transit-melange reads and writes Transit JSON values on Melange.")
 (maintainers "rcmerci <rcmerci@gmail.com>")
 (authors "rcmerci")
 (license MIT)
 (homepage "https://github.com/RCmerci/melange-transit")
 (bug_reports "https://github.com/RCmerci/melange-transit/issues")
 (source (github RCmerci/melange-transit))
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (melange (= 7.0.1-55))
  (melange-transit-core (= :version))
  (melange-edn-melange (= 0.5.0))
  (qcheck :with-test)))

(package
 (name melange-transit-jsoo)
 (synopsis "Transit JSON reader and writer for js_of_ocaml")
 (description "melange-transit-jsoo reads and writes Transit JSON values on js_of_ocaml.")
 (maintainers "rcmerci <rcmerci@gmail.com>")
 (authors "rcmerci")
 (license MIT)
 (homepage "https://github.com/RCmerci/melange-transit")
 (bug_reports "https://github.com/RCmerci/melange-transit/issues")
 (source (github RCmerci/melange-transit))
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (js_of_ocaml (= 6.5.0))
  (js_of_ocaml-compiler (= 6.5.0))
  (melange-transit-core (= :version))
  (melange-edn-core (= 0.5.0))
  (melange-edn-jsoo (= 0.5.0))
  (qcheck :with-test)))

(package
 (name melange-transit-native)
 (synopsis "Transit JSON reader and writer for native OCaml")
 (description "melange-transit-native reads and writes Transit JSON values on native OCaml.")
 (maintainers "rcmerci <rcmerci@gmail.com>")
 (authors "rcmerci")
 (license MIT)
 (homepage "https://github.com/RCmerci/melange-transit")
 (bug_reports "https://github.com/RCmerci/melange-transit/issues")
 (source (github RCmerci/melange-transit))
 (depends
  (ocaml (= 5.5.2))
  (dune (= 3.24.2))
  (melange-transit-core (= :version))
  (melange-edn-core (= 0.5.0))
  (melange-edn-native (= 0.5.0))
  ptime
  (qcheck :with-test)
  yojson))
