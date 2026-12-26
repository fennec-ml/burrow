# 0.1.0

The first release. Burrow was the data layer inside of the web framework Fennec, and is there for every program now. It gives the answers of MongoDB 8.3, of which
thousands are recorded, and says so where it does not have something.

- `burrow` is a database in an OCaml program, on disk or in memory: MongoDB's queries, updates and pipelines, indexes, transactions, live queries, files,
  texts, places, and copies while others write. A write that has returned survives a power failure.
- `Shell.doc "{ paid: false, total: { $gte: 100 } }"` reads queries as `mongosh` and MongoDB's manual write them, `ObjectId(…)`, `ISODate(…)` and `/regex/i` included.
- `burrow.ppx` makes documents values of your types: `[@@deriving collection ~name:"orders"]` on a record gives reading, writing, checks and indexes, and
  `[%q (not paid) && total >= 10.]` is a query that the compiler reads. What stands behind it is `burrow.sift`, which runs in the browser too, where a page
  with typed queries alone has 96 KB.
- The program `burrow` takes the place of a `mongod`, as one file for Linux and macOS or as an image. `mongosh`, Compass and every driver connect to it, with
  users, TLS, transactions and change streams. A program can open such a port to its own data, too.
- An address with `mongodb://` is a MongoDB server behind the same interface, so a program moves there without any other change.
- `@fennec-ml/burrow` on npm is the part in memory for browsers and every other JavaScript, with the collections of Meteor and of MongoDB's driver.
