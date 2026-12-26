(lang dune 3.17)

(name burrow)

(generate_opam_files true)

(source
 (github fennec-ml/burrow))

(authors "Anonyfox")

(maintainers "Anonyfox")

; its own, which is that of QuickJS too, and those of LMDB, Snowball, Unicode and MongoDB's C driver, which are built in: see bin/NOTICES and lib/mongoc
(license MIT OLDAP-2.8 BSD-3-Clause Unicode-DFS-2016 Apache-2.0)

(package
 (name burrow)
 (synopsis "MongoDB inside your program: on disk, in memory, in the browser")
 (description
  "What SQLite is for tables, burrow is for documents: MongoDB's queries, updates, pipelines, indexes, transactions and live queries inside your own process, without a server to run. The address decides where the data is: on disk, where a write that has returned survives a power failure, in memory for tests, or on a MongoDB server. A record is a typed document with [@@deriving collection], and a query is OCaml that the compiler checks. mongosh, Compass and every driver can connect to it. The part in memory runs in the browser, too.")
 (documentation https://ocaml.org/p/burrow/latest/doc)
 (tags
  (database mongodb driver embedded nosql document-database live-queries minimongo bson json ppx deriving validation lmdb eio))
 (depends
  (ocaml
   (>= 5.2))
  (conf-cmake :build)
  (conf-libssl
   (<> :os macos))
  (conf-pkg-config :build)
  (digestif
   (>= 1.3.0))
  (dune-configurator :build)
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  (mirage-crypto-rng
   (>= 1.2.0))
  (ppxlib
   (>= 0.36.0))
  (ptime
   (>= 1.2.0))
  (tls
   (>= 2.1.5))
  (tls-eio
   (>= 2.1.5))
  (x509
   (>= 1.2.0))
  (hunt
   (and
    (>= 0.1.4)
    :with-test))
  (js_of_ocaml-compiler
   (and
    (>= 6.3.2)
    :with-test))))
