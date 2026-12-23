# How Burrow works

For whoever changes it. What a function does is in its interface, and why a line is there is beside the line. This is about how the parts fit.

## What it is for

SQLite, for MongoDB: a database in the process, without a server to run, that MongoDB's own tools and drivers can talk to. A program that
grows out of one machine changes its address to `mongodb://` and nothing else. That only works if both mean the same by every query, so an
answer that differs from MongoDB's is a bug, and an option that Burrow does not have is refused and not passed over.

It stays one node. The log, copies and `Replica` are there for whoever wants a second one to follow. Elections, sharding and writing in
several places are what a MongoDB server is for.

## What must stay true

- What is switched off costs nothing. No feature adds work to a query or a write that does not use it.
- One writer, whose commits are shared. Whatever wants to write goes through it, and nothing waits for anything but the disk while it holds it.
- A read takes no lock and waits for nobody.
- Whoever wants to know something asks for it. The engine keeps no statistics on the way.
- Observers are called without a lock, in the order of the commits.
- `burrow.core` runs in a browser: no C, no Unix, no Eio, and no dependency.

## The layers

```
 burrow.db          one address, one signature (Backend.S), transactions
   │        ├──────────── burrow-mongoc    libmongoc; change streams become live queries
   │        ├── burrow.server              MongoDB's protocol
   │        └── burrow                     the engine
   │              ├── lib/raw              the inner loop, in C
   │              └── lib/lmdb             pages on disk
   └── burrow.core                         values, queries, the collection in memory
```

`Query` is used by both the memory and the disk, so there is one implementation of what a query means. `burrow.system` gives it what a system
knows and a browser does not: the time and the time zones.

## On disk

One LMDB file for a database. Each collection is a table from the encoded `_id` to the BSON of the document, exactly as it goes over the wire.
Each index is a table whose keys are the encoded values followed by the encoded `_id`. `Key_codec` encodes values so that bytes sort as MongoDB
sorts values, across all types, which makes every range of values a range of bytes. Keys that are too long are cut and end in a hash; the catalog
remembers that, because such an index still finds, but no longer sorts. The catalog and the log are tables too, so whatever changes them commits
with the documents, or not at all.

Vendored LMDB is 1.0, as it was released but for one line, which `lib/lmdb/dune` explains. `lmdb.c` takes it in as a whole and gives other answers to some
of what it asks the system for: `disk.c` writes its pages, and its locks among processes are those of `lock.c`, which are free again when their holder is
killed, and can be given back by another thread than the one that took them.

## What a power failure leaves

A commit gives all that it writes to the system, so the end of the process loses nothing. But the disk gets it from there in any order, and could have
a meta page by the time the power fails, and not the pages that it leads to. LMDB would wait for the disk twice in each commit, first for the pages and then
for the meta page. Here it never does, and `syncer.c` saves a state of the database now and then: all that was written goes to the disk, then the meta page
of that state goes into another file, `sync.mdb`, and that to the disk, too. No page of it is used again before a later one is saved. Whoever opens the
database first after the system was started anew puts that meta page back.

So the three levels differ only in who waits. With `Full` a write returns when a state is saved that has it, and all that wait at a time wait for the same
one. With `Relaxed` a thread saves one ten times a second, as long as there is something to save. With `No_sync` nobody does.

LMDB does not use a page again as long as somebody reads a state that is older than the page's end, and the state that is saved is always being read. But a
tenth of a second of small writes writes the same few pages thousands of times. So `pages.c` knows when a page was written as well, and those that came
and went after the last one who reads are used again at once.

## A write

A write is put into a queue. One fiber takes all that wait, gives each a child transaction, so that one that fails takes nothing else with it, and
commits them together with one wait for the disk. A single writer pays for one wait, a thousand pay for the same one.

If nobody else is writing and nothing would wait, the caller does this itself and saves the way through the queue. Then the observers hear of it, and
then the write returns.

Where one transaction writes many documents, what they have in the indexes waits in memory (`Entries`) until one of these indexes is read or the transaction
ends. Then it goes down in the order of the index: each page is written once, and gets full. An index that lets a key be there once cannot wait, for the next
document has to know.

A transaction of the program holds the writer until it ends. A `Burrow_db.transaction` finds itself through the fiber's context,
or by its thread where there is no scheduler.

## A read

It takes a transaction from the pool, which is the state of a moment, and the catalog. If another domain or process has changed the catalog since,
the transaction's number shows it, and the catalog is read again.

`Plan` turns the selector into ranges for each index and takes the one with the fewest entries, preferring one that gives the order that was asked
for. `Reader` follows it. Documents are looked at in their encoded form as long as possible: a filter, a sort, a projection and a pipeline decode only
the fields they name.

## Places

An index of places is like all others, with the number of a square as its key. The earth is put on the faces of a cube, each face is divided into four
squares, each of these into four again, and so on 28 times, down to some centimetres. `Cell` numbers them so that all that is in a square has numbers
next to each other: a square is a range of keys. A `2d` index is the same with a single face, which counts in degrees or in whatever a program measures
in. A point is one entry, that of the smallest square it is in. What is no point has an entry for each of a few squares that cover it, which also says
whether it has all of that square.

- **Inside of an area.** `Area` is a circle, a box or a polygon, prepared for many questions. `Cover` divides squares until they fit it well, and
  `Covered` makes ranges of them, more of them if the first few have many entries. What is in a square that is wholly inside is not looked at any more,
  so a count of many places reads hardly a document. The others are tested one by one.
- **From near to far.** `lib/raw/near.c` has a heap of squares, entries and documents, each with the least distance that anything in it can have. The
  nearest is taken out again and again: for a square come its parts or its entries, for an entry its document, and a document is the next one of the
  answer. So the first twenty cost about as much among a million as among a thousand. With `{category: 1, place: "2dsphere"}` a search begins at each
  category that is asked for, all in one heap. A cursor needs the last distance and key and nothing else to go on behind them.

What is on a border is decided as MongoDB does it, which was found out by asking it. A point counts as a square of a centimetre there, edges are great
circles, and on which side of an edge a point is never stays open (`Side`, `Ring`, `Leaf`). C decides about what is clearly away from every border, and
leaves the rest to `Geo`. Distances are rounded alike on every machine and in JavaScript (`Globe.products`), or two places could change their order.

## In C

`lib/raw` does the work of a read where the documents lie, in the map of the file: it walks an index or a collection by the leaf, looks the
documents up many at a time, tests them, counts, sorts and groups them, and makes OCaml's values of those that are left.

What a query means is written in OCaml, in `lib/core`, and only there. `Matcher.test`, `Sorter.keys`, `Grouping.t` and `Path.t` are data that say
what is to be done, and C reads them. When it comes to something that it does not know, like a regular expression or a decimal, it says that it is
not sure, and OCaml decides about that document, or does the whole of it. So a new operator is written once, and told to C when it is worth it.
`test/raw` gives both the same random documents and selectors and compares.

- A pointer into the map is good until the transaction ends, and in one that writes until its next write. `Store.hold` ties the memory of C to it.
- A pointer into a value of OCaml does not outlive the call, for the collector moves values.
- No call works on more than some thousand documents, since the other domains wait for it when they collect garbage.
- No length that is read from a document is trusted.

## On a MongoDB server

libmongoc waits for the network in the thread that calls it, and OCaml must not wait with it. So every connection is a thread that OCaml does
not know. A command is a job: a fiber gives it to the pool, the thread of a connection does it, and puts it into the inbox of the domain that asked.
One of the fibers that wait there reads the inbox for all. The answer is decoded where libmongoc has it, by the C of `lib/raw`.

- Whatever belongs together goes through one connection: a transaction with all that is in it, and a cursor. Others stay away from that connection
  while there is room, and only reads go there if there is none: a write could wait for the transaction, and its commit for the write.
- Reads are sent again when a connection breaks, and so are writes with a number, which the server does once however often it hears of them. For the
  rest `Unreachable` says whether it may be done.
- How long an answer takes says nothing of a server, for a command can take an hour. Its monitor does: when it does not even answer that, all who
  wait for this server go on without it, and the thread that is stuck ends whenever it can.
- A change stream waits for its answer most of the time, so it has a connection of its own.
- Sessions, retries, timeouts and the pool are done here and not by libmongoc, whose own cannot be asked from another thread. Its part is the
  protocol, TLS, logins, and which server is the primary.

`Batch` puts many writes into few commands. `Changes` turns a change stream into the news that `Live` takes: a query is read as of a time, and
what the stream tells of is in it, or not, by its time. The stream goes on from its last token when it breaks, and if the server does not remember that
far back, all is read again and compared.

A transaction that got in the way of another one runs again, as in memory. A server makes no index in a transaction, so `Tx.outside` gives it up,
makes the index, and begins again.

## Live queries

`Observer` keeps what a query has told so far. It is given each change, says whether the document came, changed or went, and only reads the window
again if the change can have moved it. Memory and disk give it their own commits, `burrow-mongoc` the documents of a change stream, of which
there is one for each database however many queries are observed.

`fence` answers the question that comes up after a write: have my observers heard of it?

## Tests

| | |
|---|---|
| `test/conformance` | The `*.txt` files have questions, and below each what a real `mongod` said. Memory has to give the same answers, with and without indexes; so do the engine, with five kinds of index, and JavaScript. `record.sh` asks again. |
| `test/contract` | What every kind of database can do, as one program that runs on all of them: memory, disk, `mongod`, and the driver against our own server. |
| `test/raw` | C against OCaml. |
| `test/durability` | The power fails. From a record of all that the engine writes and saves, files are made as a disk can have them at any moment, and each has to be whole and to have what was said to be safe. And processes are killed while they write. |
| `test/engine` | The rest of the engine: it is killed while it writes, read while its indexes change, given random queries, and compared to the memory. |
| `test/server`, `test/mongoc` | The protocol, with `mongosh` and with the driver. |
| `test/js` | The browser. |

What needs a `mongod`, `mongosh` or Node.js is skipped where there is none.
