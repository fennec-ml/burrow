(lang dune 3.17)

(name burrow)

(generate_opam_files true)

(source
 (github fennec-ml/burrow))

(authors "Anonyfox")

(maintainers "Anonyfox")

; its own, which is that of QuickJS too, and those of LMDB, Snowball and Unicode, which are built in: see bin/NOTICES
(license MIT OLDAP-2.8 BSD-3-Clause Unicode-DFS-2016)

(package
 (name burrow)
 (synopsis "MongoDB inside your program: on disk, in memory, in the browser")
 (description
  "What SQLite is for tables, burrow is for documents: MongoDB's queries, updates, pipelines, indexes, transactions and live queries inside your own process, without a server to run. The address decides where the data is: on disk, where a write that has returned survives a power failure, in memory for tests, or on a MongoDB server. mongosh, Compass and every driver can connect to it. The part in memory runs in the browser, too.")
 (documentation https://ocaml.org/p/burrow/latest/doc)
 (tags
  (database mongodb embedded nosql document-database live-queries minimongo bson lmdb eio))
 (depends
  (ocaml
   (>= 5.2))
  (digestif
   (>= 1.3.0))
  (eio
   (>= 1.2))
  (eio_main
   (>= 1.2))
  (mirage-crypto-rng
   (>= 1.2.0))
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
    (>= 0.1.3)
    :with-test))
  (js_of_ocaml-compiler
   (and
    (>= 6.3.2)
    :with-test))))

(package
 (name burrow-mongoc)
 (synopsis "burrow on a MongoDB server, by changing the address")
 (description
  "Adds mongodb:// addresses to burrow: the same collections, transactions and live queries over a MongoDB server, through libmongoc built in and linked statically. Also starts and stops a local mongod for development and tests.")
 (documentation https://ocaml.org/p/burrow-mongoc/latest/doc)
 (tags
  (database mongodb driver eio))
 (depends
  (burrow
   (= :version))
  (conf-cmake :build)
  (conf-libssl
   (<> :os macos))
  (conf-pkg-config :build)
  (dune-configurator :build)
  (eio
   (>= 1.2))
  (eio_main
   (and
    (>= 1.2)
    :with-test))
  (hunt
   (and
    (>= 0.1.3)
    :with-test))
  (ptime
   (and
    (>= 1.2.0)
    :with-test))
  (x509
   (and
    (>= 1.2.0)
    :with-test))))

(package
 (name burrow-ppx)
 (synopsis "Typed documents for burrow and MongoDB, from an OCaml record")
 (description
  "Write a record, and get its documents: [@@deriving model] reads, writes and checks them, and tells everything that is wrong at once. [@@deriving collection] puts them into a collection of burrow, with its indexes. Queries, sort orders, updates and projections are written as OCaml, and the compiler finds the field that does not exist.")
 (documentation https://ocaml.org/p/burrow-ppx/latest/doc)
 (tags
  (database mongodb ppx deriving bson json validation))
 (depends
  (ocaml
   (>= 5.2))
  (burrow
   (= :version))
  (ppxlib
   (>= 0.36.0))
  (hunt
   (and
    (>= 0.1.3)
    :with-test))))
