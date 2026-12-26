# burrow

MongoDB's documents, queries and live queries inside an OCaml program. [doc/design.md](doc/design.md) says how it works and what must stay true; read it
before changing the engine. [doc/release.md](doc/release.md) says how a version is published.

```sh
dune build @default @runtest             # everything, a minute or two; green before every commit
dune build @test/engine/runtest          # one part of it
dune exec test/engine/main.exe -- --only-file test_plans --grep "a page"
dune build @lib/core/runtest             # the tests in the code, of one library
dune build @doc                          # the documentation, in _build/default/_doc/_html, where a reference to nothing is an error
dune exec --release --workspace release.workspace bench/engine.exe     # the engine
dune exec --release --workspace release.workspace bench/databases.exe  # memory, disk and mongod side by side
```

Compare a benchmark only with another run on the same machine, a moment before or after.

- An answer that differs from MongoDB's is a bug. Do not guess what it says: add the question as a line to its topic in `test/conformance/*.txt` and run
  `record.sh`, which asks a real `mongod` and writes the answer below it. An option that Burrow does not have is refused, with MongoDB's number, never passed over.
- What every kind of database can do is tested in `test/contract`, once for all of them. `test/engine` is for what only the engine has.
- `lib/core` runs in the browser: no C, no Unix, no Eio, no dependency, and `Int` has 32 bits there. `test/js` compares its answers and its size. It is the
  npm package too, whose lite edition has stubs in `npm/lite/engine` for some modules: they have to have whatever is added to an interface.
- `lib/sift` is as pure as that. It reads a document in one pass and says only then, in a second one, what is wrong (`reader.ml`): what is right pays for no
  list of errors. `bench/types.exe` measures it. `lib/ppx/rules` is a library of its own, for a rewriter that does more in the same pass.
- The test of a function stands right below it, in the same file: `let%test`, `let%test_unit`, `let%prop`, and `let%fixture` for what only tests need. Whoever installs
  burrow gets nothing of that, and no hunt. `test/` is only for what a module cannot show by itself: a crash, a `mongod`, the program, the browser. Each folder there is
  one program with all its `test_*.ml`, so a new file needs no word elsewhere, and what a test changes for the whole process it has to put back.
- A feature that is not used costs nothing on the way of a query or a write.
- Nothing calls an observer, or waits, while it holds a lock.
- `lib/lmdb`, `lib/raw`, `lib/collation/collate.c` and `lib/mongoc/mongoc_stubs.c` are the only C of our own, but for a question to the system here and there.
  A pointer there never outlives the switch, and nothing blocks the scheduler. What a query needs of it is said in OCaml too, which decides whatever C
  is not sure about: `test/raw` compares the two.
- LMDB is vendored as it is: do not edit `mdb.c` and `midl.c`.
- Every public module has an `.mli` with an example in it, written as a program would write it. `test/doc` has the compiler read all of them, and those of
  the README and the pages in `doc`; what they speak of without saying where it is from is in its `names.ml`. One concept per file.
- The documentation shows what a program can meet. A module that is there for the engine alone comes after `(**/**)` in `query.ml`. A type of `lib/core/query`
  that other interfaces name says `@canonical`, for only then their pages have a link to it.
