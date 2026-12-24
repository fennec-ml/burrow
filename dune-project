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
 (synopsis "An embedded, durable database that speaks MongoDB")
 (description
  "MongoDB's documents, queries, updates, aggregation, indexes and live queries inside your own process: on disk with crash-safe group commits, in memory, or in the browser through js_of_ocaml. mongosh, Compass and every driver can connect to it over MongoDB's own protocol.")
 (documentation https://ocaml.org/p/burrow/latest/doc)
 (tags
  (database mongodb embedded nosql bson lmdb eio))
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
 (synopsis "Burrow over a real MongoDB server")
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
