(lang dune 2.7)
(using menhir 2.1)
(cram enable)
(generate_opam_files)
(license BSD-3-Clause)
(source (github texpresso/commode))
(maintainers "Frédéric Bour <frederic.bour@lakaban.net>")
(authors "Frédéric Bour")
(name "commode")

(package
 (name commode)
 (synopsis "C rewriting: compartments and the retcon tool (backtrackable C)")
 (description
  "commode parses, types and prints C, delimits a compartment of a program, and rewrites it with its tools: retcon makes it backtrackable, resumable, with restorable I/O and tags. Its runtime is installed in share/commode/runtime.")
 (depends
  (ocaml (>= 5.0))
  (menhir (>= 20211230))
  menhirLib
  pprint
  grenier
  ppx_deriving))
