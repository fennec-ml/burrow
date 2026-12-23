# @fennec-ml/burrow

MongoDB in memory, for browsers and every other JavaScript: its queries, updates and pipelines with the answers that MongoDB gives,
and live queries that tell you what changes.

```js
import { Collection } from "@fennec-ml/burrow";

const people = new Collection("people");

people.find({ age: { $gte: 18 } }, { sort: { name: 1 } }).subscribe((adults) => {
  console.log(adults.map((person) => person.name));
});

people.insertMany([{ name: "Grace", age: 85 }, { name: "Ada", age: 36 }, { name: "Tim", age: 17 }]);
people.updateOne({ name: "Tim" }, { $inc: { age: 1 } });

// [], [ "Ada", "Grace" ] and [ "Ada", "Grace", "Tim" ]
```

```
npm install @fennec-ml/burrow
```

- **The answers of MongoDB.** All query and update operators, all aggregation stages for documents and about 170 expressions, with
  MongoDB's rules for arrays, missing fields and numbers of different kinds. 2700 answers of a real server are recorded, and every
  version of this package has to give the same.
- **A better minimongo.** The collection of Meteor, with the names of MongoDB's driver next to those of Meteor, and with pipelines, indexes,
  transactions and validators.
- **For plain objects too.** The same language as functions for arrays that you have already.
- **No dependencies, no `eval`, no network.** It is the engine of [Burrow](https://github.com/fennec-ml/burrow), a MongoDB written in
  OCaml, compiled to JavaScript.

## A collection

Everything happens at once and returns what it found, without a promise. An `await` does no harm, so code for MongoDB's driver works.

| | |
|---|---|
| read | `find` `findOne` `countDocuments` `distinct` `aggregate` |
| write, as in MongoDB's driver | `insertOne` `insertMany` `updateOne` `updateMany` `replaceOne` `deleteOne` `deleteMany` `findOneAndUpdate` `findOneAndReplace` `findOneAndDelete` |
| write, as in Meteor | `insert` returns the `_id`. `update`, with `{ multi, upsert }`, and `remove` return how many. `upsert` returns both. |
| indexes | `createIndex` `createIndexes` `dropIndex` `indexes`. An index makes equality and `$in` on its first field quick, and a `unique` one refuses a second document with the same key. |

`find` returns a cursor, with `sort`, `skip`, `limit` and `project` as methods or as options. It can be iterated, and has `fetch` or `toArray`,
`forEach`, `map` and `count`. Each time that you read it, it says what is there now.

A document without an `_id` gets a string of 17 characters, as in Meteor. With `new Collection("people", { generateId: () => new ObjectId() })`
it gets an ObjectId, as from the driver.

What MongoDB refuses is thrown as a `MongoError` with MongoDB's number in `code`, `11000` for a duplicate. An option that this package
does not have is refused too, and not passed over.

### Several collections

```js
import { Database } from "@fennec-ml/burrow";

const db = new Database();
const books = db.collection("books"), authors = db.collection("authors");

db.transaction(() => {
  const by = authors.insert({ name: "Ursula" });
  books.insert({ title: "The Dispossessed", by });
});

books.aggregate([{ $lookup: { from: "authors", localField: "by", foreignField: "_id", as: "by" } }]).toArray();
```

The collections of a database know each other by name, for `$lookup`, `$unionWith`, `$graphLookup`, `$out` and `$merge`. If the function of a
transaction throws, nothing of it has happened.

## Live queries

`subscribe` calls you with the documents, now and once after every write that changes them. It is a new array each time, in which a
document that did not change is the same object as before. It returns the function that ends it.

With **React**:

```js
import { useMemo, useSyncExternalStore } from "react";

function useFind(query, deps) {
  const live = useMemo(() => {
    const cursor = query();
    let docs = cursor.fetch();
    return { docs: () => docs, subscribe: (changed) => cursor.subscribe((now) => { docs = now; changed(); }) };
  }, deps);
  return useSyncExternalStore(live.subscribe, live.docs);
}

const adults = useFind(() => people.find({ age: { $gte: 18 } }), []);
```

With **Svelte**, a cursor is a store: `const adults = people.find({ age: { $gte: 18 } })`, and `{#each $adults as person}`.

With **Meteor**, `new Collection("people", { tracker: Tracker })` makes whatever a computation reads reactive.

`observe` and `observeChanges` tell of every single change, as in Meteor: `added`, `changed` and `removed`, and with the place in the list
`addedAt`, `changedAt`, `movedTo` and `removedAt`, or `addedBefore` and `movedBefore`.

A write costs a live query one test of its selector, and a search in its list if it is about it. Only one with `limit` or `skip` reads
the collection again, and only when its window can have changed.

## Plain objects

```js
import { aggregate, applyUpdate, find, matcher, matches, project, sort } from "@fennec-ml/burrow";

matches({ tags: "new", price: { $lt: 10 } }, { tags: ["new", "red"], price: 7 }); // true
products.filter(matcher({ "stock.count": { $gt: 0 } }));                          // compiled once
find(products, { tags: "new" }, { sort: { price: 1 }, limit: 5 });                // your own objects
applyUpdate(product, { $push: { tags: "sale" }, $mul: { price: 0.8 } });          // a new object
aggregate(products, [{ $unwind: "$tags" }, { $sortByCount: "$tags" }]);
```

`sort` and `compare` use MongoDB's order, which has one for values of different types too, and `project` what a projection leaves.

## Values

| JavaScript | in MongoDB | comes back as |
|---|---|---|
| a number that is whole and fits in 32 bits, `5` or `5.0` | int | number |
| any other number: `5.5`, `3000000000`, `-0`, `NaN` | double | number |
| `new Double(5)` | double | number |
| bigint, up to 64 bits | long | number where that is exact, otherwise bigint. With `useBigInt64: true` always bigint. |
| `Date`, `RegExp`, `Uint8Array`, string, boolean, `null` | date, regex, binData, … | the same |
| `ObjectId`, `Decimal128`, `Timestamp`, `Binary`, … | objectId, decimal, … | the class that you gave |
| `undefined`, a function | the field is left out, and in an array it is `null` | |
| `Map`, `Set`, instances of your own classes | an object, an array, an object with the own fields. `toBSON()` is called where there is one. | |

This is what MongoDB's driver does. Only `$type` and dividing can tell an int from a double: everywhere else `5` is `5`.

The classes of the `bson` package and of Meteor work as they are, from any version. After the first one was given, or after
`setClasses(bson)`, that is also what comes back. Without that package there are small ones here with the same names.

What you put in is copied and what you get is yours: changing it does not change the collection.

`EJSON.stringify` and `EJSON.parse` are for text that loses none of this, `EJSON.clone` and `EJSON.equals` are Meteor's.

## Smaller

```js
import { Collection } from "@fennec-ml/burrow/lite";
```

This is the same without pipelines and expressions (`aggregate`, `$expr`, computed fields in projections), which it refuses. It has 74 KB
instead of 159 KB when compressed with Brotli, or 86 KB instead of 189 KB with gzip.

## TypeScript

`new Collection<Person>("people")` checks fields and their types in selectors, updates, sorting and projections, and
`findOne(id, { projection: { name: 1 } })` has the type `{ _id: string; name: string } | null`. The documents have an `_id` of type string
unless `Person` says otherwise.

## What is different

From Meteor's minimongo:

- `update` with a whole document replaces it, but not together with `multi`, which MongoDB refuses too.
- Selectors do not take functions, and `$where` does not exist. There are no `transform` and no names that end in `Async`.
- `EJSON.equals` compares as MongoDB does, for which the order of the fields matters.

From MongoDB:

- `find()` finds everything, but `find(undefined)` and `find({ _id: undefined })` find nothing, as in Meteor. A misspelt variable must not
  delete a collection.
- An update of many documents happens for all of them or for none.
- An index answers equality only, so sorting and ranges look at all documents. In memory this takes about a millisecond for 10 000.
- `$where`, `$function`, text search, vector search and collations are not there, and are refused.

## Where it runs

In browsers from 2023 on (Chrome 94, Firefox 93, Safari 16.4), Node 18, Deno, Bun and workers, as an ES module, with or without a bundler:

```html
<script type="module">
  import { Collection } from "https://esm.sh/@fennec-ml/burrow";
</script>
```

## License

MIT. `engine.js` contains parts of OCaml's standard library and of js_of_ocaml's runtime, which are under the LGPL 2.1 with an exception
that allows this without conditions for the whole.
