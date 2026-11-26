(lang dune 3.0)

(name cel)

(generate_opam_files true)

(license Apache-2.0)

(package
 (name cel)
 (synopsis "A parser and evaluator for Google's Common Expression Language (CEL)")
 (description
  "A hand-written lexer and recursive-descent parser for CEL, producing a typed AST with source positions, a printer back to CEL source, and a tree-walking evaluator with CEL's standard functions and macros.")
 (depends
  (ocaml
   (>= 4.14))
  (re
   (>= 1.10))
  (alcotest :with-test)))

(package
 (name cel-proto)
 (synopsis "Protocol buffer messages for the cel library")
 (description
  "Loads .proto schemas with ocaml-protoc's compiler library and reads and writes the protobuf binary format with pbrt, so that CEL expressions can work on protobuf messages.")
 (depends
  (ocaml
   (>= 4.14))
  (cel
   (= :version))
  (ocaml-protoc
   (and
    (>= 4.0)
    (< 5.0)))
  (pbrt
   (and
    (>= 4.0)
    (< 5.0)))
  (alcotest :with-test)))
