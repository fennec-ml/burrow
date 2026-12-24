# burrow

MongoDB's documents, queries and live queries inside your program: on disk, in memory, in the browser, or on a MongoDB server. The address
decides, the code stays the same.

- **In an OCaml program** it is what SQLite is for tables: a database in a directory, without a server to run. This page is about that.
- **As a server** it is one file that takes the place of a `mongod`, for a laptop, a test run or a small machine: [below](#a-server-of-its-own).
- **In JavaScript** it is a minimongo with all of MongoDB's queries, the npm package [`@fennec-ml/burrow`](npm/README.md).

Does it have `$lookup`, `collMod`, change streams? [One page](https://ocaml.org/p/burrow/latest/doc/mongodb.html) has every command, stage and operator of MongoDB,
says which are not here, and what is different.

```
opam install burrow
```

```dune
(executable
 (name shop)
 (libraries burrow.db eio_main))
```

```ocaml
open Burrow_core

let () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Burrow_db.connect ~sw "burrow:///tmp/shop/main" in
  let orders = Burrow_db.collection db "orders" in

  (* a live query: what it finds now, and again whenever that changes *)
  let unpaid = Backend.query ~selector:Bson.(doc [ ("paid", bool false) ]) ~sort:Bson.(doc [ ("total", int (-1)) ]) ~limit:3 () in
  let _handle = Burrow_db.subscribe orders unpaid (fun found -> Printf.printf "%d to be paid\n" (List.length found)) in

  let id = Burrow_db.insert orders Bson.(doc [ ("paid", bool false); ("total", int 40) ]) in
  let this = Bson.(doc [ ("_id", str id) ]) and pay = Bson.(doc [ ("$set", doc [ ("paid", bool true) ]) ]) in
  ignore (Burrow_db.update orders ~multi:false ~upsert:false this pay);

  List.iter (fun order -> print_endline (Bson.to_string order)) (Burrow_db.find orders (Backend.query ()))
```

```
$ dune exec ./shop.exe
0 to be paid
1 to be paid
0 to be paid
{_id: "6tEsYckjzEQENQmd2", paid: true, total: 40}
```

Start it again, and there are two orders. The directory of the database is made if it is not there. To look into it, say `burrow --dbpath /tmp/shop` and
`mongosh main`, also while the program runs.

## An address for each place

| address | where the documents are |
|---|---|
| `burrow:///var/lib/shop/main` | On disk, in this process. The last part is the name of the database. |
| `burrow://ops:secret@127.0.0.1:27017/var/lib/shop/main` | The same, and `mongosh`, Compass and every driver can connect. |
| `:memory:` | In memory, for tests. |
| `mongodb://…`, `mongodb+srv://…` | On a MongoDB server, with the package `burrow-mongoc`. |

A program begins with a file and moves to a cluster by changing its address.

For `mongodb://` it needs `opam install burrow-mongoc`, the library `burrow-mongoc` beside `burrow.db`, and `Burrow_mongoc.install ()` when the program
starts. MongoDB's C driver is built in, so the machine where the program runs needs nothing for it, but OpenSSL on Linux.

## What it does

- **MongoDB's language.** Every query operator, every update operator, every aggregation stage for documents and about 170
  expressions, with its rules for arrays, for missing fields and for numbers of different kinds. More than 7000 answers of a real
  server are recorded in this repository, and memory, disk and JavaScript are held to them.
- **Writes that last.** A write that has returned survives a crash and a power failure. Those that wait at the same time share one
  trip to the disk.
- **Damage that stays where it is.** Where a disk or another program has changed the file so that it does not fit together any
  more, there is an error, and never a crash or an endless read. The rest goes on, and a damaged index can be made anew.
- **Reads that never wait.** Each sees the state of one moment, from any domain, while others write.
- **Indexes** on several fields, into arrays, on every path with `$**`, unique, sparse, partial and expiring. All but the unique ones are built while others
  write. The planner uses them for ranges, sorting, `$or` and `$in`, and `explain` says how.
- **Columns.** An index can also have some fields of all documents side by side. Whoever counts, groups or adds up by these needs no document, and is done in a
  tenth of the time. The first page of a list in any order of these fields needs only its own documents.
- **Places**, as GeoJSON or as pairs: the nearest ones, and what is within a distance or inside of a polygon, through `2dsphere` and `2d` indexes, however
  many millions there are.
- **Texts**, with `$text` through a `text` index: by the stems of their words in fifteen languages, with phrases and a score. A program that searches texts
  links `burrow.text`.
- **The order of a language.** A `collation` of a query, an index or a whole collection compares texts as people do: without case or accents if you like,
  and `10` after `9`.
- **Money** as `Decimal128`: sums and conditions are exact, and take less than twice as long as with doubles.
- **Live queries** on every kind of database, also with `sort` and `limit`: what is there now, and then the whole list anew or only what has changed, whoever has
  written it. With 10 000 of them on one collection, a write asks only those whose value it has.
- **Transactions** as a plain function: `Burrow_db.transaction (fun () -> …)`.
- **Files** of any size, as GridFS, streamed in and out.
- **Functions in JavaScript**, as `$where`, `$function` and `$accumulator`, for whoever has them already. A program that needs them links `burrow.javascript`.
- **`$jsonSchema`** validators.
- **Operation:** copies while others write, a log to follow for replicas and for going to a moment in the past, logins, roles, TLS, and
  an event for each slow or refused command.

Through the port come change streams, views, capped collections and time series as well. The measurements of a time series lie in columns and take a twentieth of
the room, and an index of any of their fields finds a single one.

What it does not have is refused with MongoDB's number for it, and nothing is passed over in silence. It is one node, without sharding and elections: what needs
those needs a MongoDB server, which is why the address is all that changes.

## A server of its own

```sh
curl -fsSL "https://github.com/fennec-ml/burrow/releases/latest/download/burrow-$(uname -s)-$(uname -m).tar.gz" | tar xz
burrow/burrow --memory                       # keeps nothing, for tests
mkdir data && burrow/burrow --dbpath data    # keeps it in this directory
```

Or `docker run -d -p 127.0.0.1:27017:27017 -v data:/data/db ghcr.io/fennec-ml/burrow`, where the tag `mongosh` has MongoDB's shell as well.

The program `burrow` takes the place of a `mongod`. It has the options, the configuration file, the users, the log and the exit codes of one, so `mongosh`,
drivers, `mongodump`, Docker Compose, Testcontainers, `mongodb-memory-server` and Meteor stay as they are. A page of the
[documentation](https://ocaml.org/p/burrow/latest/doc/server.html) says how to change over, and what to know of users, TLS and copies.
[Another one](https://ocaml.org/p/burrow/latest/doc/moving.html) brings the data of a `mongod` here, and back again.

## How fast

One operation on 20 000 documents with four indexes, in microseconds on an Apple M5 with other programs running. `mongod` runs on the
same machine:

| | memory | disk | `mongod` |
|---|--:|--:|--:|
| find by `_id` | 0.7 | 1.3 | 120 |
| find 10 by an index | 2.1 | 4.9 | 145 |
| 20 of a sorted feed | 3.3 | 6.1 | 157 |
| count 4000 by an index | 2.3 | 3.1 | 787 |
| look at all of them | 536 | 489 | 5060 |
| group all of them | 1540 | 930 | 5920 |
| insert | 3.1 | 11 | 122 |
| update by `_id` | 3.3 | 8.2 | 145 |

The writes here do not wait for the disk. One that does takes as long as the disk, 4 ms on this one, and with 1000 writers at once it is
12 µs for each. `dune exec --release bench/databases.exe` and `bench/engine.exe` measure your machine.

The server is one file of 16 MB, answers 20 ms after its start, and idles with 13 MB of memory.

## In the browser

`burrow.core` has the values, the whole query language and the collection in memory, without C, Unix or Eio, and
[js_of_ocaml](https://ocsigen.org/js_of_ocaml) compiles it. A page can hold a copy of what a server publishes and ask it the same questions:

```ocaml
let todos = Minimongo.create ()
let () = on_message (fun doc -> Minimongo.put todos doc)
let first_five = Minimongo.(fetch (find todos ~sort:(Bson.doc [ ("due", Bson.int 1) ]) ~limit:5 ()))
```

All of it together is 160 KB when compressed, and a test keeps it there.

JavaScript and TypeScript get the same as an npm package, [`@fennec-ml/burrow`](npm/README.md), whose collections are like those of Meteor and
of MongoDB's driver.

## The parts

| library | |
|---|---|
| `burrow.db` | `Burrow_db`: one database for every address. Most programs need only this. |
| `burrow-mongoc` | `Burrow_mongoc`: MongoDB servers, and a `mongod` for tests that ends with the program. |
| `burrow.text` | `Burrow_text`: text indexes and `$text`, on all kinds of databases. |
| `burrow.javascript` | `Burrow_javascript`: `$where`, `$function` and `$accumulator`, on all kinds of databases. |
| `burrow` | `Burrow.Engine`: the database on disk, with all that only it can do. |
| `burrow.server` | `Burrow_server`: MongoDB's protocol in front of it. |
| `burrow.core` | `Bson`, `Query`, `Minimongo`, extended JSON and GridFS. Runs in the browser. |
| `burrow.system`, `burrow.collation` | For a program with nothing but `burrow.core`: a clock, time zones by name, and the orders of the languages. |
| the program `burrow` | A server of its own, in the place of a `mongod`. |

OCaml 5.2 or later, on Linux and macOS. The [documentation](https://ocaml.org/p/burrow/latest/doc) says how large a program becomes by each, and what to know
of operation, and [doc/design.md](doc/design.md) how it works.

## License

MIT. Built in are LMDB, under the OpenLDAP Public License, the stemmers of Snowball, under a BSD license, QuickJS, under the MIT license as well, and
data of Unicode. Whoever passes on a program with Burrow in it passes on [bin/NOTICES](bin/NOTICES) too, which has these licenses and those of the
packages of OCaml that Burrow is made with. For `burrow-mongoc` there are those of MongoDB's C driver, Apache License 2.0, beside the package's own.
