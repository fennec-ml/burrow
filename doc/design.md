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
   │        ├──────────── burrow.mongoc    libmongoc; change streams become live queries
   │        ├── burrow.server              MongoDB's protocol
   │        └── burrow                     the engine
   │              ├── lib/raw              the inner loop, in C
   │              └── lib/lmdb             pages on disk
   └── burrow.core                         values, queries, the collection in memory
```

`Query` is used by both the memory and the disk, so there is one implementation of what a query means. `burrow.system` gives it what a system
knows and a browser does not: the time, the time zones, and from `burrow.collation` the orders of the languages, which are too much to download.

## In memory

A collection is one value that never changes: the documents by their places in the order of insertion (`Docs`), and these places by the `_id` and
by the keys of each index (`Entries`, a balanced tree). A write makes the next value, which shares nearly all of it. So a reader takes what is there
and needs no lock, and a transaction keeps the old one, to go back to it or to see what others have written meanwhile.

The indexes are asked by the planner of the engine, see below. `Minimongo` does not name it: an index brings the functions that do, so a page that
makes none does not load any of this.

## On disk

One LMDB file for a database. Each collection is a table from the encoded `_id` to the BSON of the document, exactly as it goes over the wire.
Each index is a table whose keys are the encoded values followed by the encoded `_id`. `Key_codec` encodes values so that bytes sort as MongoDB
sorts values, across all types, which makes every range of values a range of bytes. Numbers that are equal have the same bytes whatever their type, and small
ones take few of them: two for 7, three for 30 000, and nine at most for any number but a decimal. Keys that are too long are cut and end in a hash; the
catalog remembers that, because such an index still finds, but no longer sorts. The catalog and the log are tables too, so whatever changes them commits with
the documents, or not at all.

Values that are equal have the same key, as `5`, `5.0` and `NumberLong(5)`, or `null` and a field that is not there. Which one it was stands beside the key
(`Beside`), and also how long the `_id` at its end is, in which order the fields lie in the document, and whether the document has other entries. All
that takes a single byte unless there is something to say. So an entry has what its document has in these fields, or says that only the document has it.

Vendored LMDB is 1.0, as it was released but for a few lines, which `lib/lmdb/mdb.awk` puts in and explains. `lmdb.c` takes it in as a whole and gives
other answers to some of what it asks the system for: `disk.c` writes its pages, and its locks among processes are those of `lock.c`, which are free again
when their holder is killed, and can be given back by another thread than the one that took them.

A process that is forked has the memory of its parent, but none of its threads and none of its places in these files. So what was open is closed there
(`Store.is_of_parent`), and what there is once in a process is made anew (`Process.once`): a thread of the parent may just have locked it.

## What a power failure leaves

A commit gives all that it writes to the system, so the end of the process loses nothing. But the disk gets it from there in any order, and could have
a meta page by the time the power fails, and not the pages that it leads to. LMDB would wait for the disk twice in each commit, first for the pages and then
for the meta page. Here it never does, and `syncer.c` saves a state of the database now and then: all that was written goes to the disk, then the meta page
of that state goes into another file, `sync.mdb`, and that to the disk, too. No page of it is used again before a later one is saved. Whoever opens the
database first after the system was started anew puts that meta page back, and so does the first one after the disk was pulled out and connected again
(`burrow_disk_run` tells both).

Such a record counts when the disk has it, and not as soon as it can be read. Whoever wrote it may have been killed before that, or the disk has failed to
take it, and after a failure a system may say of the same bytes that they are there. So who finds one and does not know writes it once more and waits for the
disk, before a page of the state before it is used again or its record goes. And once the disk has failed, nothing is saved until the file is opened anew.

So the three levels differ only in who waits. With `Full` a write returns when a state is saved that has it, and all that wait at a time wait for the same
one. With `Relaxed` a thread saves one ten times a second, as long as there is something to save, and up to fifty times if a change stream has to tell what
was written, for that must not be lost any more. With `No_sync` nobody does.

LMDB does not use a page again as long as somebody reads a state that is older than the page's end, and the state that is saved is always being read. But a
tenth of a second of small writes writes the same few pages thousands of times. So `pages.c` knows when a page was written as well, and those that came
and went after the last one who reads are used again at once.

## One commit of several databases

Each database is a file of its own, and no two files change in the same moment. So a commit of several (`Engine.in_all`, `together.c`) has one more file, and
that this file is there is the decision. Before that, each database has all pages of its new state, but not the meta page that leads to them, and beside the
meta pages a note: which one it will be, and where the decision is to be looked for. After that the meta pages are put in place, one after the other.

If the process is killed on the way, everything needed to go on lies in each database by itself. The lock file says that a state was made ready, so whoever
comes next to write or to read looks for the decision. If there is one the meta page is put in place, and if not, this has never happened. After a power
failure whoever opens the database finds the note, and does the same.

For that all of it goes to the disk in this order: the pages and the notes, then the decision, and then whatever one of them saves by itself. The order is all
that is needed, and nobody waits until any of it is there. If the power fails before the disk has the decision, all of them are as they were, and that is
what `Relaxed` allows. If one of them has saved this state, the disk has the decision, and the others have it by that. So with `Full` the commit waits until
one of them is saved, and has to do so for no other that it has written to. One that it has only read is waited for as well: what it has read there can be from
somebody who is still waiting for the disk. Two disks know nothing of the order of each other, so there it is waited for, and each database until it has this
state on its own disk: it may be opened one day while the other disk is not there. And that is how Linux keeps any order: it waits.

A disk can fail instead. If it refuses the pages or the notes, the commit is refused as well and has not happened. If it refuses the decision, that cannot
be taken back, for the disk may have it after all: it holds as soon as it can be read, whatever the system has said when it was written. So the commit goes
through, in all of its databases, and nobody sees it in one of them and not in another. But those that are to be safe from a power failure have failed then:
who waits for them is told so, and nothing more is written there. When they are opened anew, the commit is there in all of them or in none. Whoever finds a
decision writes it once more, too, before going by it. And a system says only once that something was lost: so those who have a file open together ask it
one after the other, and nobody asks again after the disk has failed.

When a database has saved its state it needs the decision no longer and puts a mark into that file, and whoever puts the last mark deletes it. Both the file
and the marks say which commit they are of: after a power failure there can be bytes of another file in their place, also of an older decision. The file lies in
the directory of the first database, and if that is dropped meanwhile it stays there until the others are done.

The next such commits do not wait for that. When a database has put its part of the next one in order, the disk has the decision before it, and whoever finds
that needs the older ones no more. So it puts the marks for those by itself. But only a note leads to the file of a decision, and if the power fails after the
note is gone and before the disk has the mark, that file would stay there for ever. For this reason a note is written over only when the disk has the mark, or
knows that the file is gone. Nobody waits for that either: there is room for four notes, which take turns, and by the time that a place is needed again the
commits in between have put the mark in order with their own pages.

Transactions that come at the same time share all this, as single writes share a trip to the disk. The first one goes by itself, and those who come meanwhile go
together, whichever databases they write into: that is one commit with one decision. In the logs each is still one by itself, with a time of its own. If one
of them is refused, the others are done without it.

A copy of a directory has the note as well. If it lies beside the others it finds the decision, but its mark does not count, for it is not the one that is
waited for. If it lies anywhere else it finds none, and is as it was before that commit. What `Engine.backup` writes has no note.

## What a damaged file does

LMDB follows whatever number it finds in a page. In a file that a disk or another program has changed, that leads to where there is nothing, or round in a
circle. So `sound.c` looks at each page when somebody comes to it for the first time after the file was opened: that it is the one that was looked for, that
its entries fill it without a gap and their keys are in order, and that the pages they lead to are there. Two bits remember that for each page of the file.
From then on it is only seen whether the page is still this one.

The rest is found on the way. Every leaf is as deep as the record of its tree says, which rules out circles, and who goes from one page to the next has to
come to greater keys. That a page is in two places at once only LMDB can notice, when it writes, and it would end the program: here this ends the call.
A list of free pages is looked at when it is taken, and so is what `sync.mdb` says.

There are no checksums. A letter that is another one now is still a letter.

## A write

A write is put into a queue. One fiber takes all that wait, gives each a child transaction, so that one that fails takes nothing else with it, and
commits them together with one wait for the disk. A single writer pays for one wait, a thousand pay for the same one.

If nobody else is writing and nothing would wait, the caller does this itself and saves the way through the queue. Then the observers hear of it, and
then the write returns.

Where one transaction writes many documents, what they have in the indexes waits in memory (`Entries`) until one of these indexes is read or the transaction
ends. Then it goes down in the order of the index: each page is written once, and gets full. An index that lets a key be there once cannot wait, for the next
document has to know.

An index of a collection with many documents is built while others write. It is in the catalog from the beginning, as one that is not finished: no query uses
it, and whoever writes keeps its entries right. Those of the documents that were there before are gathered, sorted, and written in their order. If another
process writes meanwhile, which knows nothing of what is gathered here, they are entered document by document. In the end one transaction makes all usable that
were asked for together, and writes them into the log. So a build is a row of short transactions, and can end after each of them: when the time of its command is
over, or when the index is dropped, or its collection. What there is of it is dropped then. One whose process has ended is finished by the next that opens the
database. A unique index is built in a single transaction, and nobody else writes until it is there.

`$out` and `$merge` write while the pipeline still reads, so that a large result is never in memory as a whole. Only a pipeline that reads what its
`$merge` writes, or what its transaction has written before, comes to its end first. An update or a removal of many reads some
of them, writes those, and goes on behind them. Where an index leads to them, in which a change can move them, it knows the keys of all before it changes the
first.

A transaction of the program holds the writer until it ends. A `Burrow_db.transaction` finds itself through the fiber's context,
or by its thread where there is no scheduler.

## Many who write at the same time

A client that thinks between two statements of a transaction must not keep all others from writing. So it has a draft (`Engine.draft`): a writer of its own,
which goes on from the state in which it began. The pages that it writes stay in memory, with numbers behind those of the file, and never go there
(`lib/lmdb/draft.c`). To the statements it is a database like any other, with a catalog and a log of its own (`Draft`). It sees one moment and what it has
written itself, it waits for nobody, and nobody waits for it.

A draft claims each document that it changes, and each key of an index that has every key only once (`Claims`), and looks then whether it is still as it was. So
the second of two is refused at that write (112), and not at its end. A write into the database itself can heed the claims, and wait until the draft is over
(`Engine.together ~heeds`), or not: then it is done, and the draft is refused when it is to be committed.

A commit brings what has changed, and not what was asked. The state in which the draft began and the one that it has come to are trees with most of their
pages in common, so what differs is found without reading the rest (`Between`). That is written into the newest state. Where others have written in the same
table, each of these documents is compared with what it was. So a commit takes as long as there are changes, however large the table is, however long the
client has thought, and whatever others have done meanwhile.

A client's transaction has a draft of each database that it uses, and all of them begin in one moment (`Transaction`). Which ones it will use is not known at
its first statement, so the states of all that are open are kept then (`Engine.now`), which costs next to nothing. Where there are more than a few, that are
those that were used together before. Another one is as it was if its log has nothing since, and else the transaction has to be begun anew (246). In the end
one commit brings what there is in all drafts, and in the logs of all of them it has one time, so whoever reads these as one finds one transaction.

## A read

It takes a transaction from the pool, which is the state of a moment, and the catalog of that state. If another process has changed the catalog, the
transaction's number shows it, and the catalog is read again. After that nothing that others do concerns the read, however long it takes. Who changes the
catalog leaves the copy that readers have as it is, and puts another one in its place (`Catalog.show`). The tables of what is dropped are only emptied, and
that is not seen by a transaction which began before.

`Facts` takes from the selector what it says of single fields, `Bounds` makes ranges of keys of that, and `Plan` puts them together for each index and
takes the way that costs least: so much for a step from one entry to the next, for a document that is fetched, and for one that has to be sorted. Where
several would do, the entries in their ranges are counted, or on disk estimated from the pages, and the scan begins where the estimate has been. Where much
depends on the choice, a few entries of each way are read first, to see how many of them have what is asked of the later fields. An index can help although
it begins with a field of which nothing is said: if that has few values, the scan jumps from one of them to the next. An order can also come from several
ranges that are merged, or go down by one field and up by the next, as `{stars: -1, _id: 1}` does: then an index that goes up by both is read backwards
from one group with the same first values to the next, and forwards in each. An `$or` can have an index for each of its branches. If they can all go
through the same one, that is a single scan with the ranges of all of them. And the `_id`, with which every entry ends, is one more field of each index: so
the next page of a list, `{$or: [{at: {$lt: t}}, {at: t, _id: {$lt: x}}]}`, lies between two keys. If the documents come in the order that was asked for
but it cannot be known how soon enough of them match, the plan has a second one, for when that takes too long.

If only the first few are wanted and the entries of an index have what they are sorted by, it is the entries that are sorted. No document is fetched then but
those that are given, and those that have to say themselves whether they match: these are asked in that order, until enough of them do. The scan is over as soon as
all the others can only come later: with an index on the time alone the latest few are found by their time and their name after a look at those few and at
others of the same second. And in an index on a kind and a time it goes on with the next kind there. That can take too long as well, and has a second plan too,
which is followed as soon as so few match that it would be sooner at its end.

An index on `$**` has an entry for each path of a document with its value, where the others have one for the values of their fields: the path is encoded as one
more value before it. So all that is known of one path lies together, and the planner sees such an index as many (`Key.on_path`): one on `$_path` and the
path for each path that a query names, which goes through `Facts`, `Bounds` and `Reader` like any other. What is not there has no entry. So it helps only
where a query wants something to be there, and not for `null`, for `$ne`, or for an order alone. Which paths lead into arrays or have values that are too long
is noted among the entries (`Wildcard.note`), for the catalog would grow with each new path.

An index of columns leads to no document: it has the values of some of their fields (`Blocks`). A block is about a thousand documents that lie one behind the
other in the collection. It has a record for each field with their values side by side, in as few bytes as are quick to read: once if all are the same, some
bits that say which of a few different ones it is, the distance from the least number, or the values as they are (`packed.h`). What is written is only noted at
first, and later many notes go into their blocks together (`packing.c`). Whoever reads puts the notes over the blocks and has batches of values, which is what
a calculation in C works on, wherever they come from (`stored.c`, `batch.h`). `Column_way` says what that costs, with
the documents that have to be looked up for what is not there. A calculation can also be the first ones in an order (`ordered.c`): it keeps the keys of the best
so far, and the documents of those are looked up at the end. To `Plan` that is what it is with the entries of another index that have all that a query sorts by.

`Reader` follows the plan. Documents are looked at in their encoded form as long as possible: a filter, a sort and a pipeline decode only the fields they name,
and of a projection that computes nothing C makes the result by copying (`Shown`), be it one line of an invoice that has a thousand. Those that are equal in an
order come as the index has them, for MongoDB promises nothing there; in memory they come as they were inserted.

A page that is not in memory has to come from the disk, and in the time that one takes there could come dozens. So whoever goes through a table asks for the
next leaves before they are needed, and whoever looks up many documents asks for all of their pages before waiting for the first (`ahead.c`). Only the system
knows what is in memory, and to ask it takes longer than the work on most pages, so the clock decides: who has waited asks, and as long as everything is there
nobody does. If only a few documents are wanted, and hardly any count, as many are looked up at once as it should take to find those that are missing, as far as the
others tell. Those that were not needed yet are there for the next call.

## Places

An index of places is like all others, with the number of a square as its key. The earth is put on the faces of a cube, each face is divided into four
squares, each of these into four again, and so on 28 times, down to some centimetres. `Cell` numbers them so that all that is in a square has numbers
next to each other: a square is a range of keys. A `2d` index is the same with a single face, which counts in degrees or in whatever a program measures
in. A point is one entry, that of the smallest square it is in. What is no point has an entry for each of a few squares that cover it, which also says
whether it has all of that square.

- **Inside of an area.** `Area` is a circle, a box or a polygon, prepared for many questions. `Cover` divides squares until they fit it well, and
  `Covered` makes ranges of them, more of them if the first few have many entries. What is in a square that is wholly inside is not looked at any more,
  so a count of many places reads hardly a document. The others are tested one by one. Both kinds are one list in the order of the keys, so whoever wants
  an order, or goes on behind a key, need not know of areas.
- **From near to far.** `lib/raw/near.c` has a heap of squares, entries and documents, each with the least distance that anything in it can have. The
  nearest is taken out again and again: for a square come its parts or its entries, for an entry its document, and a document is the next one of the
  answer. So the first twenty cost about as much among a million as among a thousand. With `{category: 1, place: "2dsphere"}` a search begins at each
  category that is asked for, all in one heap. A cursor needs the last distance and key and nothing else to go on behind them.

What is on a border is decided as MongoDB does it, which was found out by asking it. A point counts as a square of a centimetre there, edges are great
circles, and on which side of an edge a point is never stays open (`Side`, `Ring`, `Leaf`). C decides about what is clearly away from every border, and
leaves the rest to `Geo`. Distances are rounded alike on every machine and in JavaScript (`Globe.products`), or two places could change their order.

## Time series

Measurements with the same meta and nearly the same time are one document, a `Bucket`. It has them by columns, all values of one field side by side and each
as the difference to the one before it (`lib/raw/column.c`): so a measurement takes a few bytes, and one field of many is read without the others. And it says
of each field which value is the least and which the greatest.

`Bucket_query` makes two queries of one: which buckets can have a measurement that matches, and in which of them all measurements do. The first goes the way of
every query, and only the buckets that it finds are unpacked (`Unpacked`), with the fields that are needed. In those that the second finds as well nothing is
tested any more.

The least and the greatest say much of a time and nothing of an id, for each bucket has ids from nearly the first to nearly the last. So an index of a measured
field does not have these two, as MongoDB's do, but an entry for each value in the bucket, as if each measurement was a document (`Measured`). That finds the
one measurement among millions that has an id, and those that are nearest to a place. A further measurement makes an entry only if the bucket does not have its
value yet. The entry does not say of which type a number is, as others do, for the next one can be equal and of another type.

## The order of a language

A text has a sort key: bytes that are in the order of the language as the texts are, and the same ones for two that a collation takes for equal.
`Collation.value` puts it in the place of every text in a value, and what compares values behind that knows of no language. The constants of a query go
through it once, a value of a document only where it meets a text, and what an index has when it is written.

- So an index serves a query for texts if both have the same collation, and one for anything else always (`Selector.of_keys`). Who says none has that of
  the collection (`Vars.within`).
- The keys are MongoDB's, byte for byte, for it shows them: in the bounds that `explain` tells, and when it says what would be in a unique index twice. It has them
  from ICU 57.
- `collate.c` makes nearly all of them, some thirty times as fast as `Sort_key.make` in OCaml does. It reads what `Letters` writes down of an order: eight bytes
  for a character, in pages of 256 that are made when a text first has one of these. Where marks may have to change places, or a letter is not what it is
  elsewhere, it says that it does not know. If the first letter of a text tells the answer, no more of a key is made.
- `burrow.collation` has the order that all languages share, in 88 KB, and what each of them does to it, in 312 KB. More than half of that is Chinese, Japanese and
  Korean. All of it is text, which is read when somebody asks for a language first: 6 ms for the common order, 1 ms for a language, 10 ms for Chinese.
- `lib/collation/generate` writes both. It needs a MongoDB server and nothing else, for that says the sort key of any text. It asks for each character that there
  is, finds out which ones are one letter when they stand together, and takes only what makes the same keys then.

## Texts

`burrow.core` knows of a text index only what everybody has to know (`Text_index`, `Text_way`): a record of functions, which `Burrow_text.install` brings.
So the stems of fifteen languages are in no program that searches no texts. Without them no such index can be made (67), and a collection that has one already can be
read past it, and changed only where the index would not have to know of it. JavaScript has none: `lib/text` counts with 63 bits.

- **The words** are those of version 3 of MongoDB's text indexes. Which letters separate words, what is left of one without its case and its diacritics
  (`Letters`), and which words a language leaves out was found out by asking a server about each of them. The stems are those of Snowball. Most of a text is
  made of few words, so what one is known by is found out once (`Vocabulary`).
- **A document has a number**, in the order in which they come, and gets a new one when its texts change. Under it the index has the `_id`, and how many words
  each string of the document has. The list of a word has the numbers of its documents, as distances, and how often it is there: one byte or two for most.
  The score is worked out from that by who asks for it, and is MongoDB's to the last bit.
- **Parts.** The lists of the documents that come together are a part of the index, written once from the first word to the last and never changed (`Segment`).
  Eight parts of about the same size become one, a piece of that with each write, so that nobody waits for it (`Shelf`). What a transaction writes waits until it
  ends or somebody searches in it, for many documents together are less work (`Text_writer`). For documents that are there already, large parts are gathered
  and sorted outside of any transaction, and only written in one.
- **A search** goes through the lists of its words in windows of 64 documents, and each word says with some bits what it knows of each of them (`Window`).
  For the best twenty no more than the best twenty are kept, or 1024 if there are other conditions beside the words, and sixteen times as many for who goes on.
- **A phrase** is a piece of the text, and not a row of words: "ten a" is in "often a". Beside its stem the index has each word as it was written, without case
  and diacritics. So it knows which documents have words with such an end and such a beginning, and only these are read (`Evidence`).
- **A cursor** holds no transaction. It goes on by the numbers (`Text_index.reading`), whichever parts there are by then.

The first record says in which format the index is. One of another version is refused (38): it has to be made again, by whoever drops it or lets `validate`
repair it.

## Functions in JavaScript

`burrow.core` knows of them only what they are asked (`Script.machine`), a record of functions as with texts, which `Burrow_javascript.install` brings. The
engine is QuickJS. It was made for programs that run functions of their own, and these come from anybody, so there is something around it:

- **It stops.** A function has a stack of its own. About every tenth of a millisecond it is left where it is, and OCaml asks whether others want to go on,
  whether the command has time left, and whether somebody has killed it. Then the function goes on, or never does: nobody has to end it from within.
- **Its memory is its own**, 100 MB at most, and is given back as a whole. A function that wants more has ended there, whatever it was at.
- **A document has only its bytes** until somebody asks for a field, or changes one. So a function costs what it reads, and not what the documents have.
- **Every command has a machine of its own**, made when the first function is called. No other one sees what is left in it.

`lib/javascript/README.md` says where QuickJS comes from, and what is changed in it.

## In C

`lib/raw` does the work of a read where the documents lie, in the map of the file: it walks an index or a collection by the leaf, looks the
documents up many at a time, tests them, counts, sorts and groups them, and makes OCaml's values of those that are left.

What a query means is written in OCaml, in `lib/core`, and only there. `Selector.test`, `Sorter.keys`, `Grouping.t` and `Path.t` are data that say
what is to be done, and C reads them. When it comes to something that it does not know, like a regular expression, it says that it is
not sure, and OCaml decides about that document, or does the whole of it. So a new operator is written once, and told to C when it is worth it.
`test/raw` gives both the same random documents and selectors and compares.

Decimals are among what it knows, for money is made of them. Their 16 bytes are compared with any other number as they lie, and added with 34 digits
(`decimal.c`), in a sum of their own that begins with the first one: whoever has none pays nothing.

What a pipeline or a `distinct` asks of very many documents is such data as well: the fields, the test, what makes a group, and what is calculated for each
(`Calculation.t`). A scan hands over up to 256 documents at once. One pass through each of them finds all of these fields (`gather.c`), and then one field
after the other is tested and calculated with (`condition.c`, `group.c`). Between the two there are only columns of values (`batch.h`), so whoever calculates
does not know where they come from.

Expressions are data, too (`Formula.t`): a list of operations, each on what those before it have given, and what occurs twice is there once. C does them for 64
rows at a time (`desk.c`), and for each row only what somebody asks for, so a `$cond` computes nothing in vain. What the stages before a `$group` make of a
document are more operations in the same list, and a `$match` among them is a gate: a row that does not get through counts no more. Where C does not know what
comes out for one row, OCaml says what that one has there, or that it is a mistake.

What becomes of the documents that count is said there too: groups, an order and the first of it (`ordered.c`), or only how many they are. And groups are such
a source again (`grouped.c`). So the stages behind a `$group` go on with the groups as others do with documents (`Chain`), and none of them is made into a
document but for a stage that is OCaml's, or in the end. For a client these are written once, by C.

If they are very many, threads of C help (`many.c`). The documents are cut into pieces, and the groups are in 16 parts, by the hash of their key. Whoever reads
a piece leaves its rows bound together by parts, and each part takes what is bound for it from one piece after the other. So every group gets its rows in the
order in which one thread alone would have given them to it, and what comes of it is the same to the last digit with any number of threads. They are no
domains and touch no value of OCaml (`helpers.c`), so nobody waits for them. All calculations that go on at the same time share them, and they are gone some
seconds after the last one.

- A pointer into the map is good until the transaction ends, but into what that has written itself only until its next write. `Store.hold` ties the
  memory of C to it.
- A pointer into a value of OCaml does not outlive the call, for the collector moves values.
- No call works on more than some thousand documents, or on more of a large one than a few milliseconds take, since the other domains wait for it when
  they collect garbage. What multiplies is counted: a document that has very much for very many conditions is left to OCaml, which lets others go on.
- No length that is read from a document is trusted, and no page is gone to but through `page_of_tree`, which has looked at it.

## For MongoDB's clients

`lib/server` is a mongod to whoever connects, but it is the program itself that answers: each connection is a fiber beside its own. `Commands` is the one
table of all commands, with their fields, whether they write, and what they are in a transaction; `Access` says what right each takes. The other files are
called after what they are about. They only turn a question into one to the engine, and its answer into MongoDB's: what a query means is not decided here.

- Documents go from the map of the file to the socket as the bytes that they are, or those that a projection leaves of them, unless a projection or a stage
  computes something. C copies those of an answer into the array that is sent (`Gathered`), and the socket reads them there. OCaml's collector knows
  nothing of that memory, so whoever has such an answer gives it back.
- A transaction of a client has a draft, and its statements are the ordinary commands, done there (`Transaction`). A write outside of transactions waits
  for those that have changed the same, and so does a command that changes a collection which they use (`Heed`). A client may never come back, so there is a
  most of the memory for all drafts together, and of many that each keep an old state the one that was silent for the longest time ends.
- A write that has a number is written down with its answer in the commit that does it (`Retries`), so what is sent twice is done once, also after a crash.
- MongoDB's tools copy a time series as it lies in a mongod, by asking for its buckets with `rawData`. Ours are other ones, so theirs are made for that
  (`Raw_bucket`), as a mongod checks them, and what comes in as one is taken apart. It keeps its id, so that nothing is there twice. A mongod compresses
  its own (`Raw_column`): this form was found out by asking one for the same measurements in both ways, and what it was not seen to write is refused.
- One command can work for long inside a single document, or grow without end. `Pace` in `lib/core` counts such steps and calls back now and then. For a
  command that is where others go on, and where it ends when its time is over, it has taken too much memory, somebody kills it, or its client has gone
  (`Running`). `Turns` in the engine says in whose name a fiber works just then, since one often writes for others and must not end with them.
- Every length that comes from a client is checked before anything is made for it, and there is a most of whatever a client can leave behind: cursors,
  sessions, statements of a transaction, answers that nobody fetches.
- Thousands of clients may be connected that say nothing. They wait in a queue of the system, and Eio for all of them as for one file (`Arrivals`): on
  macOS and in most containers it looks at each file that somebody waits for whenever something comes.

A mongod is asked for each answer first, for the documentation does not say which mistake is told first, nor with which number.

## The log and change streams

A database keeps a log if somebody has asked for it: a program, a server that is a replica set, or the first change stream. Then each write also puts what it
did into a table, in its own transaction: the new document, or the one that took the place of another, what has changed in one (`Delta`, as in MongoDB's own
log), which one has gone, or what became of a collection. How a document was before is there only if its collection asks for it. Later writes take away what
has become too old or too much.

All that a transaction has written has one time, later than all before it. This time and the place in the transaction are the token of a change stream. So
tokens sort like what they stand for, are good after a restart as well, and the server has to remember nothing of who has one. If a client has written in
several databases with it, the log of each says how much of it the databases before this one have, in the order of their names (`Oplog.share`).

- **Each stream reads for itself.** `Logs` goes through the log from where a stream was, and `Changes` makes the events of it that the stream asks for. So one
  who is slow holds up nobody and takes no memory, and hears it if the log does not reach back that far any more.
- **Nobody looks for nothing.** Of hundreds of streams one or two want to hear of a write. So `Listeners` reads each entry once for all who wait, finds those
  that it can concern by the values that their conditions ask for, as `Live` does it for live queries, and wakes them. This is no more than a hint: what a
  stream tells, `Changes` alone decides. One that nobody has asked for a minute is not told any more until somebody asks again, and then it looks by itself:
  a program that is killed leaves its streams behind for half an hour, and no write is to pay for them.
- **What is told is on the disk**, for who has heard of it must not find it gone after a power failure. To save a state writes the same few pages again
  each time. So on behalf of the streams that happens fifty times a second at most, and they hear earlier if a write waits for the disk anyway.
- **Several logs are read in the order of their times**, for a stream of the whole deployment. Before an event is told, nothing earlier may still come from
  another database. So each commit says in the memory that all processes share when it takes its time, and `Store.settle` makes sure that whatever is written
  from now on is later than some time. What is earlier and has it already, or is on its way to the disk, is waited for, and nothing else. An answer without
  an event says by its token until when that was so: who waits for a write of their own knows then that there was nothing.
- **Other processes** that wait are told through the lock file, which the system watches for them (`bell.c`). Nothing is looked at again and again.
- **Ids** are made by chance, from a state of each process and domain. One that was forked would go on with that of the other and make the same, so it
  begins with a new one (`Id.forks`).

A copy that follows another database (`Replica`) has the same log, with the same numbers and times. It does nothing by itself that would be in it, like
letting documents expire, until something else is written into it.

## On a MongoDB server

libmongoc waits for the network in the thread that calls it, and OCaml must not wait with it. So every connection is a thread that OCaml does
not know. A command is a job: a fiber gives it to the pool, the thread of a connection does it, and puts it into the inbox of the domain that asked.
One of the fibers that wait there reads the inbox for all. The answer is decoded where libmongoc has it, by the C of `lib/raw`.

From sixteen fibers on a small command takes as long as in C, and a large answer as long as it takes to make OCaml's values of it. With one fiber alone a
Mac is slower than it has to be, and that is not ours: before `eio_posix` runs a fiber whose file is ready it polls once more, and on macOS a poll that
finds nothing takes 14 µs, and more when the machine is busy. Each request that comes to a server within an application pays for that as well. The program
`burrow` has nothing else to do: it waits itself for a client that asks one thing after the other (`arrivals.ml`), which takes half as long.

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
what the stream tells of is in it, or not, by its time. A server that keeps no earlier states, like our own, reads what there is by now, and then `Observer`
finds that some of the news is none. The stream goes on from its last token when it breaks, and if the server does not remember that far back, all is read
again and compared.

A transaction that got in the way of another one runs again, as in memory. A server makes no index in a transaction, so `Tx.outside` gives it up,
makes the index, and begins again.

## Live queries

Whoever has a collection tells `Live` what a commit has written, each document as it was and as it is. Memory and disk know that, and `burrow.mongoc`
gets the documents of a change stream, of which there is one for each database however many queries are observed.

- Queries that are the same are one, however many observe them.
- `Routes` finds those that a document can concern by the values that they ask for. One for a room stands under this room, and only those that ask for no
  value, like a range, are asked about every document. So 10 000 people who each watch their own room make a write no slower.
- `Observer` says what the change means for a query: which document came, changed or went. For that it keeps nothing, except on a server, whose change
  stream does not say how a document was, and where there is a `skip` or a `limit`. Of such a window it keeps the documents up to its end and as many
  behind it, and reads again only when more than those have left.
- A `$text` is asked of the document that has changed, by the index but not in it: that takes some 20 µs for a mail and a search. What was found is kept,
  for if the index is made anew with other weights or fields, all is read again and compared.
- A commit is told at once, with what came of it, and not what went in and out again meanwhile.
- Where a thousand commits wait for a slow observer, what comes after them is kept as the two states of the file that it lies between, and told in one
  piece. Whoever begins meanwhile has read a state between those two, so a new piece begins there.
- What is read at the beginning are the fields that the query shows or sorts by. Whole documents are copied as they lie in the file, and each becomes a value
  only when it is told: whoever passes them on holds one of them, and not all. How many match (`observe_count`) is counted once, and from then on what
  comes and goes; only behind a server the `_id`s are read and kept for that.

`fence` answers the question that comes up after a write: have my observers heard of it? On a server they have when the change stream has come to the time
of the write.

## The npm package

`npm` makes a package for JavaScript, which is the directory `_build/default/npm`. Its `engine.js` is `lib/core`, compiled once more next to a small
runtime and to modules that do with what JavaScript has what OCaml brings along itself: `printf`, tables, the time zones, the capital letters.
That makes it a quarter smaller than a page of OCaml with the same.

- `Value` turns JavaScript's values into those of BSON and back. That is most of what a read costs, so it asks of a document only the
  fields that a selector or a pipeline names, and gives each out once.
- `Lists` keeps the live lists. `Live` does not know at which place in the list something came, which an `observe` of Meteor is told.
- The lite edition is the same with other modules in `npm/lite/engine` for expressions, pipelines, indexes, schemas and places, which refuse. Whoever
  adds to the interface of one of them adds it there too, or the compiler says so.
- JavaScript has room for some ten thousand calls, and not for one for each element of an array. `test/js/wide.mjs` runs with less.

## Tests

What a function does is tested right below it, in its own file: a third of all tests, and everything there is for `lib/core` and `lib/sift`. Each folder in `test` has what one
module cannot show:

| | |
|---|---|
| `test/conformance` | The `*.txt` files have questions, and below each what a real `mongod` said. Memory has to give the same answers, with and without indexes; so do the engine, with five kinds of index, and JavaScript. `record.sh` asks again. |
| `test/contract` | What every kind of database can do, as one program that runs on all of them: memory, disk, `mongod`, and the driver against our own server. |
| `test/raw` | C against OCaml, on tables in a file. |
| `test/places`, `test/numbers` | Places and numbers by chance, for the others. |
| `test/durability` | The power fails. From a record of all that the engine writes and saves, files are made as a disk can have them at any moment, and each has to be whole and to have what was said to be safe. Processes are killed while they write, and the disk fails and is well again. Whatever it says of which pages are in memory, the answers stay the same. |
| `test/engine` | The rest of the engine: it is killed while it writes, read while its indexes change, given random queries, and compared to the memory. |
| `test/db` | An address, and transactions among fibers and threads. |
| `test/server`, `test/mongoc` | The protocol, with `mongosh` and with the driver. |
| `test/bin` | The program `burrow`: its options and its configuration file, its log, how it begins and how it ends. |
| `test/js` | The browser: pages of OCaml, built as they are for whoever installs Burrow, and the npm package with its types. `driver.mjs` is a program for MongoDB's driver, and `driver.txt` what that answered it. `@test/js/registry` installs it beside TypeScript, a bundler and `bson`, for which it needs the network, and `@test/js/speed` compares it with mingo. |
| `test/doc` | The examples of the README, of these pages and of each interface, which the compiler has to understand. |

What needs a `mongod`, `mongosh` or Node.js is skipped where there is none.
