(lang dune 3.18)

(using dune_site 0.1)

(name dataprep)

(version 0.1.0)

(generate_opam_files true)

(source
 (github ahrefs/ocaml-dataprep))

(authors "Lukasz Stafiniak")

(maintainers "Lukasz Stafiniak <lukstafi@gmail.com>")

(license "BSD-2-Clause")

(package
 (name dataprep)
 (synopsis "Dataset loaders and utilities for OCaml machine learning")
 (description
  "A minimalistic library providing dataset loaders (MNIST, CIFAR-10, etc.), synthetic data generators (half moons, circles), and tokenizer utilities for OCaml machine learning projects.")
 (sites
  (share data))
 (depends
  (ocaml
   (>= 5.1.0))
  dune
  dune-site
  (base
   (>= v0.17.0))
  stdio
  (camlzip
   (>= 1.11))
  csv
  curl
  yojson
  pcre2
  uunf
  uutf)
 (tags
  (datasets machine-learning mnist cifar tokenizer)))
