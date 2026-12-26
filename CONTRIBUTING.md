# Contributing

With OCaml 5.2 or later, opam brings the rest:

```sh
opam install . --deps-only --with-test
dune build @default @runtest
```

Whoever touches C code also runs `test/sanitized.sh`: the same tests, with each read, write and calculation checked.

What needs a `mongod`, `mongosh` or Node.js is skipped where there is none.

- [doc/design.md](doc/design.md) says how it works, what must stay true, and which tests there are.
- [CLAUDE.md](CLAUDE.md) has the rules for a change. They are for people too.
- An answer that differs from MongoDB's is a bug. The best report is a few documents, the question, and what a `mongod` says to it. A correction comes with that
  question in `test/conformance`.
- What endangers somebody's data or server is not for an issue: [this way](https://github.com/fennec-ml/burrow/security/advisories/new) only the maintainers
  read it.
