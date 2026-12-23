# burrow

MongoDB's documents, queries and live queries inside your OCaml program. On disk, in memory, in the browser, or on a MongoDB
server: the address decides, the code stays the same.

```ocaml
open Burrow_core

let () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Burrow_db.connect ~sw "burrow:///var/lib/shop/main" in
  let orders = Burrow_db.collection db "orders" in
  let open_orders = Bson.(doc [ ("paid", bool false) ]) in

  let _watching =
    Burrow_db.observe_changes orders (Backend.query ~selector:open_orders ())
      ~added:(fun id order -> Printf.printf "%s is new: %s\n" id (Bson.to_string order))
      ~changed:(fun _ _ _ -> ())
      ~removed:(fun id -> Printf.printf "%s is paid\n" id)
  in
  let id = Burrow_db.insert orders Bson.(doc [ ("paid", bool false); ("total", int 40) ]) in
  ignore
    (Burrow_db.update orders ~multi:false ~upsert:false
       Bson.(doc [ ("_id", str id) ])
       Bson.(doc [ ("$set", doc [ ("paid", bool true) ]) ]))
```

| address | where the documents are |
|---|---|
| `:memory:` | In memory, for tests. |
| `burrow:///var/lib/shop/main` | On disk, in this process. There is no server to run. |
| `burrow://ops:secret@127.0.0.1:27017/var/lib/shop/main` | The same, and `mongosh`, Compass and every driver can connect. |
| `mongodb://…`, `mongodb+srv://…` | On a MongoDB server, with the package `burrow-mongoc`. |

A program begins with a file and moves to a cluster by changing its address.

## Set up

```
opam install burrow
```

```dune
(executable
 (name shop)
 (libraries burrow.db eio_main))
```

For `mongodb://` addresses, `opam install burrow-mongoc`, add `burrow-mongoc` to the libraries, and call `Burrow_mongoc.install ()`
when the program starts. MongoDB's C driver is built in: nothing has to be there on the machine where the program runs.

## What it does

- **MongoDB's language.** Every query operator, every update operator, every aggregation stage for documents and about 170
  expressions, with its rules for arrays, for missing fields and for numbers of different kinds. 4000 answers of a real server
  are recorded in this repository, and memory, disk and JavaScript have to give the same.
- **Writes that last.** A write that has returned survives a crash and a power failure. Those that wait at the same time share one
  trip to the disk.
- **Damage that stays where it is.** Where a disk or another program has changed the file so that it does not fit together any
  more, there is an error, and never a crash or an endless read. The rest goes on, and a damaged index can be made anew.
- **Reads that never wait.** Each sees the state of one moment, from any domain, while others write.
- **Indexes** on several fields, into arrays, unique, sparse, partial and expiring. All but the unique ones are built while others write. The planner uses
  them for ranges, sorting, `$or` and `$in`, and `explain` says how.
- **Places**, as GeoJSON or as pairs: the nearest ones, and what is within a distance or inside of a polygon, through `2dsphere` and `2d` indexes, however
  many millions there are.
- **Texts**, with `$text` through a `text` index: by the stems of their words in fifteen languages, with phrases and a score. A program that searches texts
  links `burrow.text`.
- **The order of a language.** A `collation` of a query, an index or a whole collection compares texts as people do: without case or accents if you like,
  and `10` after `9`.
- **Live queries** on every kind of database, also with `sort` and `limit`: what is there now, and then what changes. With 10 000 of them on
  one collection, a write asks only those whose value it has.
- **Transactions** as a plain function: `Burrow_db.transaction (fun () -> …)`.
- **Files** of any size, as GridFS, streamed in and out.
- **`$jsonSchema`** validators.
- **Operation:** copies while others write, a log to follow for replicas and for going to a moment in the past, logins, roles, TLS, and
  an event for each slow or refused command.

Through the port come change streams, views, capped collections and time series as well, whose measurements lie in columns and take a twentieth of the room.

`$where` and everything else that runs JavaScript, encrypted fields, and the `$search` and `$vectorSearch` of Atlas are not there, and saying so is all that
Burrow does with them: no option is passed over in silence. It is one node, without sharding and elections. What needs those needs a MongoDB server, which is
why the address is all that changes.

## A server of its own

```
burrow --dbpath /var/lib/burrow
docker run -d -p 27017:27017 -v data:/data/db ghcr.io/fennec-ml/burrow
```

The program `burrow` takes the place of a `mongod`. It has the options, the configuration file, the users, the log and the exit codes of one, so `mongosh`,
drivers, `mongodump`, Docker Compose, Testcontainers, `mongodb-memory-server` and Meteor stay as they are. It is one file of 14 MB for Linux and macOS, answers
21 ms after its start, and idles with 13 MB of memory. A page of the [documentation](https://ocaml.org/p/burrow/latest/doc/server.html) says how to change over, and
what is different.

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
| `burrow.core` | `Bson`, `Query`, `Minimongo`, extended JSON and GridFS. Runs in the browser. |
| `burrow.db` | `Burrow_db`: one database for every address. Most programs need only this. |
| `burrow.text` | `Burrow_text`: text indexes and `$text`, on all kinds of databases. |
| `burrow` | `Burrow.Engine`: the database on disk, with all that only it can do. |
| `burrow.server` | `Burrow_server`: MongoDB's protocol in front of it. |
| the program `burrow` | A server of its own, in the place of a `mongod`. |
| `burrow-mongoc` | `Burrow_mongoc`: MongoDB servers, and a `mongod` for tests that ends with the program. |

OCaml 5.2 or later, on Linux and macOS. The [documentation](https://ocaml.org/p/burrow/latest/doc) has a page on operation, and
[doc/design.md](doc/design.md) says how it works.

## License

MIT. LMDB, in `lib/lmdb`, is under the [OpenLDAP Public License](lib/lmdb/LICENSE), the stemmers, in `lib/text/stem`, under the
[BSD license of Snowball](lib/text/stem/LICENSE), and the orders of the languages, in `lib/collation`, are data under the [license of Unicode](lib/collation/LICENSE).
MongoDB's C driver, which `burrow-mongoc` builds and links, is under the Apache License 2.0.
