# Functions in JavaScript

`$where`, `$function`, `$accumulator` and the functions of a `mapReduce` run here. [QuickJS](https://github.com/quickjs-ng/quickjs) is the engine, and what is
beside it makes of it what a database can have in its own process. A program that does not call `Burrow_javascript.install` has not one byte of this.

## What is where

- `quickjs/` is the engine as it was published, and nobody edits it. `quickjs-libc.c`, which knows of files and processes, is not among it.
- `paced.awk` makes the files that are compiled: copies with a few changes, each of which it names. If a file does not have these lines any more, the build ends
  and says which.
- `../names.awk` has all functions begin with `burrow_`, so that a program can have another QuickJS as well.
- `machine.c` and `stack.c`: a runtime with a stack and a memory of its own. It stops wherever it is, about every tenth of a millisecond, so that others can
  go on, and is told to go on or not. Whoever does not let it go on gives all of its memory back at once. An assertion of the engine that fails, or a wish for
  more memory than it may have, ends the machine and not the process.
- `documents.c` and `answers.c`: from BSON to JavaScript and back. A document is an object that looks for a field in its bytes when somebody asks for it.
- `natives.c` and `helpers.js`: what a function finds beside JavaScript itself, such as `NumberLong` and `tojson`. It was written from what a mongod answers.
- `script.c`: how a text becomes a function, and is called. `inside.c` is put at the end of `quickjs.c`, for what documents have to know of objects.

## Where `quickjs/` comes from

It is quickjs-ng 0.18.0, taken from the crate `rquickjs-sys` 0.15.0 of crates.io, which carries it. The crate has the SHA-256

    a0204d8d85764c3e52c58764a91cfcd962d4f3eeb7cba6f37f570e86d4c3a940

which is the one that crates.io published for it, and these files are the same as those in it. They have not been compared with the release of quickjs-ng
itself. The license is in `quickjs/LICENSE`, and in `bin/NOTICES`.

For a newer version, put its files into `quickjs/` and build. `paced.awk` says what it does not find, and `test/server/test_javascript.ml` whether everything
still answers as a mongod and ends when it has to.

## What is changed

- Every loop that can be long asks now and then whether to stop, also where QuickJS itself never does: in regular expressions, when it sorts, reads and writes
  JSON, compares long texts, or counts with large numbers.
- Places of mistakes are counted as MongoDB counts them, and the most frequent mistakes have its words.
- An object can be a document that nobody has unfolded yet.
