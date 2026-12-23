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
- `burrow.core` runs in a browser: no C, no Unix, no Eio, and `re` as its only dependency.

## The layers

```
 burrow.db          one address, one signature (Backend.S), transactions
   │        ├──────────── burrow-mongoc    libmongoc; change streams become live queries
   │        ├── burrow.server              MongoDB's protocol
   │        └── burrow                     the engine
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

Vendored LMDB is 1.0, with a named semaphore for the writer: its default on Linux is a mutex that only the thread that took it can release, and a
commit here waits for the disk in another thread than the one that began it.

## A write

A write is put into a queue. One fiber takes all that wait, gives each a child transaction, so that one that fails takes nothing else with it, and
commits them together with one wait for the disk. A single writer pays for one wait, a thousand pay for the same one.

If nobody else is writing and nothing would wait, the caller does this itself and saves the way through the queue. Then the observers hear of it, and
then the write returns.

A transaction of the program holds the writer until it ends. A `Burrow_db.transaction` finds itself through the fiber's context.

## A read

It takes a transaction from the pool, which is the state of a moment, and the catalog. If another domain or process has changed the catalog since,
the transaction's number shows it, and the catalog is read again.

`Plan` turns the selector into ranges for each index and takes the one with the fewest entries, preferring one that gives the order that was asked
for. `Reader` follows it. Documents are looked at in their encoded form as long as possible: a filter, a sort, a projection and a pipeline decode only
the fields they name.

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
| `test/engine` | The rest of the engine: it is killed while it writes, read while its indexes change, given random queries, and compared to the memory. |
| `test/server`, `test/mongoc` | The protocol, with `mongosh` and with the driver. |
| `test/js` | The browser. |

What needs a `mongod`, `mongosh` or Node.js is skipped where there is none.
