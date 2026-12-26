<img src="https://raw.githubusercontent.com/fennec-ml/burrow/main/.github/scene.png" alt="burrow. Your data, safe inside your program. A fennec sleeps in its den under the dunes, curled around what it keeps.">

**A burrow is where a fennec keeps what matters: close, warm, and safe from every storm.** This one keeps your data. It is MongoDB inside your program: the same documents,
queries, pipelines and live queries, without a server to run.

- **Next to nothing to wait for.** Finding a document takes a millionth of a second instead of a trip to a server: about 90 times as fast as asking a `mongod` on the same machine.
- **One address decides.** Memory for tests, a directory in production, a MongoDB cluster when you outgrow one machine. The code stays the same.
- **Your types, checked.** Write a record, and documents are values of it. The compiler reads your queries, and nothing wrong gets in.
- **Live.** Subscribe to any query, and hear at once when its answer changes, whoever changed it.
- **Safe.** What has been written survives a crash and a power failure.
- **Everything you know works.** `mongosh`, Compass and the driver of every language connect to it. More than 7000 answers of a real MongoDB are part of its tests.

Three ways to have it:

| | | |
|---|---|---|
| **In an OCaml program** | what SQLite is for tables | `opam install burrow`, and read on |
| **As a server** | in the place of a `mongod`: one file of 16 MB that starts in 20 ms | [A server of its own](#a-server-of-its-own) |
| **In the browser** | the queries of your server on the page itself, with 170 KB | [npm `@fennec-ml/burrow`](npm/README.md), or [js_of_ocaml](#in-the-browser) |

## Start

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
  let unpaid = Backend.query ~selector:(Shell.doc "{ paid: false }") ~sort:(Shell.doc "{ total: -1 }") ~limit:3 () in
  let _handle = Burrow_db.subscribe orders unpaid (fun found -> Printf.printf "%d to be paid\n" (List.length found)) in

  let id = Burrow_db.insert orders (Shell.doc "{ item: 'shovel', total: 40, paid: false }") in
  ignore (Burrow_db.update orders Bson.(doc [ ("_id", str id) ]) (Shell.doc "{ $set: { paid: true } }"));

  List.iter (fun order -> print_endline (Bson.to_string order)) (Burrow_db.find orders (Backend.query ()))
```

```
$ dune exec ./shop.exe
0 to be paid
1 to be paid
0 to be paid
{_id: "6tEsYckjzEQENQmd2", item: "shovel", total: 40, paid: true}
```

Start it again, and there are two orders. To look inside, also while it runs: `burrow --dbpath /tmp/shop` and `mongosh main`.

`Shell.doc` reads a query just as MongoDB's manual shows it. What a user typed in goes beside it as a value, with `Bson`, so nobody can slip a query of their own into yours.

## Your types

With `burrow.sift` among the libraries and `(preprocess (pps burrow.ppx))`, a record is all it takes:

```ocaml
open Burrow_core
open Burrow_sift

module Order = struct
  type t = {
    id : string;
    item : string; [@trim] [@non_empty "What is it?"]
    total : float; [@min 0.]
    paid : bool; [@default false]
    tags : string list;
  }
  [@@deriving collection ~name:"orders"]

  let () = [%index item; desc total]
end

module Db = Typed.Make (Burrow_db)

let orders = Db.open_ (Burrow_db.collection db) Order.collection
let shovel = Db.create orders { id = ""; item = "shovel"; total = 40.; paid = false; tags = [ "garden" ] }
let unpaid = Db.find orders ~where:Order.([%q (not paid) && total >= 10.]) ~sort:Order.([%sort total desc]) ()
let _ = Db.update orders ~where:Order.([%q id = shovel.id]) Order.([%set paid = true])
```

A field that does not exist is a mistake where you write it. A value that breaks a rule comes back with everything that is wrong, ready for a form, and the database holds
everybody else to the same rules. The indexes are made when you open the collection, and those you no longer declare are removed. `Sift.decode_json` reads what an API or a form
sends with the same checks, in the browser too. An order with ten fields and four lines is read and checked in a quarter of a microsecond.

## One address decides

| address | where the documents are |
|---|---|
| `:memory:` | In memory, for tests. |
| `burrow:///var/lib/shop/main` | On disk, in this process. The last part is the name of the database. |
| `burrow://ops:secret@127.0.0.1:27017/var/lib/shop/main` | The same, and `mongosh`, Compass and every driver can connect. |
| `mongodb://…`, `mongodb+srv://…` | On a MongoDB server, a replica set, or Atlas. |

Nothing else changes: not the code, not what is linked. MongoDB's own C driver is built in, so the machine where the program runs needs nothing but OpenSSL on Linux.

## How fast

One operation on 20 000 documents with four indexes, in microseconds, on an Apple M5. `mongod` runs on the same machine, and a call to it goes through a socket:

| | memory | disk | `mongod` |
|---|--:|--:|--:|
| find by `_id` | 0.7 | **1.3** | 120 |
| find 10 by an index | 2.1 | **4.9** | 145 |
| 20 of a sorted feed | 3.3 | **6.1** | 157 |
| count 4000 by an index | 2.3 | **3.1** | 787 |
| look at all of them | 536 | **489** | 5060 |
| group all of them | 1540 | **930** | 5920 |
| insert | 3.1 | **11** | 122 |
| update by `_id` | 3.3 | **8.2** | 145 |

A write that waits until the disk has it takes as long as the disk, 4 ms here, and with 1000 writers at once 12 µs for each. `dune exec --release --workspace release.workspace bench/databases.exe` measures your
machine.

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

Burrow is one node. For sharding and elections there is MongoDB itself, one change of the address away. [One page](https://ocaml.org/p/burrow/latest/doc/mongodb.html) has every
command, stage and operator, and whatever is not here is refused with MongoDB's number for it, never passed over in silence.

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

## In the browser

`burrow.core` has the values, the whole query language and the collection in memory, without C, Unix or Eio, and
[js_of_ocaml](https://ocsigen.org/js_of_ocaml) compiles it. A page can hold a copy of what a server publishes and ask it the same questions:

```ocaml
let todos = Minimongo.create ()
let () = on_message (fun doc -> Minimongo.put todos doc)
let first_five = Minimongo.(fetch (find todos ~sort:(Bson.doc [ ("due", Bson.int 1) ]) ~limit:5 ()))
```

All of it together is 170 KB when compressed. A page whose queries come from the typed functions of `burrow.sift` begins with `Minimongo.plain ()` instead and
has 96 KB: expressions, places, schemas and regular expressions then come along only with a function that needs them. Tests keep both there.

JavaScript and TypeScript get the same as an npm package, [`@fennec-ml/burrow`](npm/README.md), whose collections are like those of Meteor and
of MongoDB's driver.

## The parts

| library | |
|---|---|
| `burrow.db` | `Burrow_db`: one database for every address. Most programs need only this. |
| `burrow.sift` | `Sift`, `Typed`: documents as values of your types, on all kinds of databases. Runs in the browser. |
| `burrow.ppx` | Writes the above from a record: `[@@deriving collection]`, `[%q …]`. |
| `burrow.mongoc` | `Burrow_mongoc`: commands to a MongoDB server that `burrow.db` has no function for, and a `mongod` for tests that ends with the program. |
| `burrow.text` | `Burrow_text`: text indexes and `$text`, on all kinds of databases. |
| `burrow.javascript` | `Burrow_javascript`: `$where`, `$function` and `$accumulator`, on all kinds of databases. |
| `burrow` | `Burrow.Engine`: the database on disk, with all that only it can do. |
| `burrow.server` | `Burrow_server`: MongoDB's protocol in front of it. |
| `burrow.core` | `Bson`, `Query`, `Minimongo`, extended JSON and GridFS. Runs in the browser. |
| `burrow.system`, `burrow.collation` | For a program with nothing but `burrow.core`: a clock, time zones by name, and the orders of the languages. |
| the program `burrow` | A server of its own, in the place of a `mongod`. |

OCaml 5.2 or later, on Linux and macOS. The [documentation](https://ocaml.org/p/burrow/latest/doc) says how large a program becomes by each, and what to know
of operation, and [doc/design.md](doc/design.md) how it works.

## The family

A fennec is the fox of the desert, where OCaml lives. [Fennec](https://github.com/Anonyfox/fennec) is the web framework, and its parts stand on their own feet:
[**hunt**](https://github.com/fennec-ml/hunt) finds the bugs, **burrow** keeps the data safe, [**paw**](https://github.com/fennec-ml/paw) touches the network.

## License

MIT. Built in are LMDB, under the OpenLDAP Public License, the stemmers of Snowball, under a BSD license, QuickJS, under the MIT license as well, and
data of Unicode, and MongoDB's C driver, under the Apache License 2.0. Whoever passes on a program with Burrow in it passes on [bin/NOTICES](bin/NOTICES) too, which has these licenses and those of the
packages of OCaml that Burrow is made with. Those of the driver are beside them where opam puts the documentation.

Made by [Fox](https://anonyfox.com).
