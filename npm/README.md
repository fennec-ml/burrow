# @fennec-ml/burrow

MongoDB in memory, for browsers and every other JavaScript: its queries, updates and pipelines with the answers that MongoDB gives,
and live queries that tell you what changes.

```
npm install @fennec-ml/burrow
```

```js
// people.mjs
import { Collection } from "@fennec-ml/burrow";

const people = new Collection("people");

people.find({ age: { $gte: 18 } }, { sort: { name: 1 } }).subscribe((adults) => {
  console.log(adults.map((person) => person.name));
});

people.insertMany([{ name: "Grace", age: 85 }, { name: "Ada", age: 36 }, { name: "Tim", age: 17 }]);
people.updateOne({ name: "Tim" }, { $inc: { age: 1 } });

// [], [ "Ada", "Grace" ] and [ "Ada", "Grace", "Tim" ]
```

- **The answers of MongoDB.** All query and update operators, all aggregation stages for documents and about 170 expressions, with
  MongoDB's rules for arrays, missing fields and numbers of different kinds. About 3000 answers of a real server are recorded, and every
  version of this package has to give the same.
- **A better minimongo.** The collection of Meteor, with the names of MongoDB's driver next to those of Meteor, and with pipelines, indexes,
  transactions and validators.
- **For plain objects too.** The same language as functions for arrays that you have already.
- **No dependencies, no `eval`, no network.** It is the engine of [Burrow](https://github.com/fennec-ml/burrow), a MongoDB written in
  OCaml, compiled to JavaScript.

## A collection

Everything happens at once and returns what it found, without a promise. An `await` does no harm, so a program for MongoDB's driver works
with these collections, unless it calls `then` or `catch` instead.

| | |
|---|---|
| read | `find` `findOne` `countDocuments` `distinct` `aggregate` |
| write, as in MongoDB's driver | `insertOne` `insertMany` `updateOne` `updateMany` `replaceOne` `deleteOne` `deleteMany` `findOneAndUpdate` `findOneAndReplace` `findOneAndDelete` |
| write, as in Meteor | `insert` returns the `_id`. `update`, with `{ multi, upsert }`, and `remove` return how many. `upsert` returns both. |
| indexes | `createIndex` `createIndexes` `dropIndex` `indexes` |

`find` returns a cursor, with `sort`, `skip`, `limit` and `project` as methods or as options. It can be iterated, and has `fetch` or `toArray`,
`forEach`, `map` and `count`. Each time that you read it, it says what is there now. Wherever a selector goes, an `_id` by itself does too:
`people.findOne(id)`.

An index serves what it serves in MongoDB: equality, ranges, `$in`, `$or`, the beginning of a string, and sorting. It can be `unique`,
`sparse`, partial, `2dsphere`, `2d` or `hashed`, or be on every path with `$**`. Up to some thousand documents you will hardly notice that
there is none, and `explain()` of a cursor says which one was used.

A document without an `_id` gets a string of 17 characters, as in Meteor. With `new Collection("people", { generateId: () => new ObjectId() })`
it gets an ObjectId, as from the driver.

What MongoDB refuses is thrown as a `MongoError` with MongoDB's number in `code`. That of a duplicate is `11000`, and `keyValue` says what
is there already, as `{ email: "ada@example.com" }`. An option that this package does not have is refused too, and not passed over.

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
transaction throws, nothing of it has happened. When it returns the transaction is over, so it cannot be `async`: `await` what it needs
before it begins.

### Keeping it

A collection is gone with the page. `EJSON` makes a text of its documents in which dates, ids and all else stay what they are, for `localStorage`, a file, or
a message:

```js
import { EJSON } from "@fennec-ml/burrow";

people.insertMany(EJSON.parse(localStorage.getItem("people") ?? "[]"));
people.find().subscribe((all) => localStorage.setItem("people", EJSON.stringify(all)));
```

## Live queries

`subscribe` calls you with the documents, now and once after every write that changes them. It is a new array each time, in which a
document that did not change is the same object as before. It returns the function that ends it.

With **React**:

```jsx
import { useMemo, useSyncExternalStore } from "react";

function useFind(query, deps) {
  const live = useMemo(() => {
    const cursor = query();
    let docs = cursor.fetch();
    return { docs: () => docs, subscribe: (changed) => cursor.subscribe((now) => { docs = now; changed(); }) };
  }, deps);
  return useSyncExternalStore(live.subscribe, live.docs, live.docs);
}

function Adults() {
  const adults = useFind(() => people.find({ age: { $gte: 18 } }, { sort: { name: 1 } }), []);
  return <ul>{adults.map((person) => <li key={person._id}>{person.name}</li>)}</ul>;
}
```

In TypeScript the hook is `function useFind<T, D>(query: () => Cursor<T, D>, deps: DependencyList): D[]`.

With **Svelte** a cursor is a store:

```svelte
<script>
  import { people } from "./people.js";
  const adults = people.find({ age: { $gte: 18 } }, { sort: { name: 1 } });
</script>

<ul>{#each $adults as person (person._id)}<li>{person.name}</li>{/each}</ul>
```

With **Vue** it goes into a `shallowRef`:

```js
const adults = shallowRef([]);
onScopeDispose(people.find({ age: { $gte: 18 } }, { sort: { name: 1 } }).subscribe((docs) => { adults.value = docs; }));
```

With **Meteor**, `new Collection("people", { tracker: Tracker })` makes whatever a computation reads reactive.

`observe` and `observeChanges` tell of every single change, as in Meteor: `added`, `changed` and `removed`, and with the place in the list
`addedAt`, `changedAt`, `movedTo` and `removedAt`, or `addedBefore` and `movedBefore`.

A write costs a live query one test of its selector, and a search in its list if it is about it. Only one with `limit` or `skip` reads
the collection again, and only when its window can have changed.

## Plain objects

```js
import { aggregate, applyUpdate, compare, find, matcher, matches, project, sort } from "@fennec-ml/burrow";

matches({ tags: "new", price: { $lt: 10 } }, { tags: ["new", "red"], price: 7 }); // true
products.filter(matcher({ "stock.count": { $gt: 0 } }));                          // compiled once
find(products, { tags: "new" }, { sort: { price: 1 }, limit: 5 });                // your own objects
applyUpdate(product, { $push: { tags: "sale" }, $mul: { price: 0.8 } });          // a new object
aggregate(products, [{ $unwind: "$tags" }, { $sortByCount: "$tags" }]);
project(product, { price: 1 });                                                   // { price: 10 }
sort(products, { price: 1 });                                                     // the same objects in a new array
["ten", 10, null, 2].sort(compare);                                               // [ null, 2, 10, "ten" ]
```

`sort` and `compare` use MongoDB's order, which has one for values of different types too.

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

This is what MongoDB's driver does, except for `undefined`, which it stores as `null` unless it is told to ignore it. In a selector it is
`null` here too. Hardly anything but `$type` can tell an int from a double: everywhere else `5` is `5`.

The classes of the `bson` package, from version 4 on, and those of Meteor work as they are. After the first one was given, or after
`setClasses(bson)`, that is also what comes back. Without that package there are small ones here with the same names.

What you put in is copied and what you get is yours: changing it does not change the collection.

`EJSON.stringify` and `EJSON.parse` are for text that loses none of this, in MongoDB's format, and `EJSON.clone` and `EJSON.equals` are
Meteor's. Text that is not in that format, as `{"$numberInt": "five"}`, is refused.

## Smaller

```js
import { Collection } from "@fennec-ml/burrow/lite";
```

This is the same without pipelines, expressions (`$expr`, computed fields in projections), indexes, `$jsonSchema` and places, and it
says so when it is asked for one of them. Compressed with Brotli it has about 70 KB instead of 170 KB, and with gzip 80 KB instead of
200 KB.

## How fast

In Node on an Apple M5, with 10 000 documents of nine fields, in milliseconds. Next to it is [mingo](https://github.com/kofrasa/mingo) 7,
whose results are your own objects, while these here are copies:

| | burrow | mingo |
|---|--:|--:|
| look at every document for two fields | 1.4 | 2.1 |
| the same as a filter of plain objects | 1.9 | 2.1 |
| `$or` with a nested field and an array | 2.6 | 4.1 |
| the first 20 of all, sorted by two fields | 1.7 | 3.5 |
| all of them, sorted by a date | 39 | 14 |
| `$match`, `$group` and `$sort` | 2.2 | 2.0 |
| insert all of them | 17 | |
| find 1000 by their `_id` | 2.1 | |
| update 1000 by their `_id` | 2.7 | |
| the same with a live query of the first 20 | 3.1 | |

`dune build @test/js/speed` in the repository measures it on your machine.

A collection needs more room than your objects do. One of these documents takes 1.8 KB in Chrome, and 0.3 KB as an object: ten thousand of
them are 18 MB.

## TypeScript

`new Collection<Person>("people")` checks fields and their types in selectors, updates, sorting and projections, and
`findOne(id, { projection: { name: 1 } })` has the type `{ _id: string; name: string } | null`. The documents have an `_id` of type string
unless `Person` says otherwise. Of a path such as `"address.city"` only the first name is checked, and of a pipeline the stages. What comes out
of one you say yourself: `aggregate<{ _id: string; n: number }>([…])`.

## What is different

From Meteor's minimongo:

- `update` with a whole document replaces it, but not together with `multi`, which MongoDB refuses too.
- Selectors do not take functions, and `$where` does not exist. There are no `transform` and no names that end in `Async`.
- A whole number in 32 bits is an int, as MongoDB's driver has it, and any other a double. In minimongo all are doubles.
- `EJSON.equals` compares as MongoDB does, for which the order of the fields matters.

From MongoDB:

- `find()` finds everything, but `find(undefined)` and `find({ _id: undefined })` find nothing, as in Meteor. A misspelt variable must not
  delete a collection.
- An update of many documents happens for all of them or for none.
- Nothing expires: `expireAfterSeconds` is only remembered.
- Which letters are the same without regard to case is what JavaScript says, whose Unicode can be newer than that of MongoDB.
- `$where`, `$function`, `$accumulator`, text indexes, vector search, `$score`, `$rankFusion`, `$scoreFusion` and collations are not there, and are refused.

## Where it runs

In browsers from March 2022 on (Chrome and Edge 95, Firefox 92, Safari 15.4), in Node from version 20 on, Deno, Bun and workers, as an ES
module, which Node also takes with `require`. A bundler is not needed:

```html
<script type="module">
  import { Collection } from "https://esm.sh/@fennec-ml/burrow";
</script>
```

## License

MIT. `engine.js` contains parts of OCaml's standard library and of js_of_ocaml's runtime, which are under the LGPL 2.1 with an exception:
whatever contains them can have any license. [NOTICES](NOTICES) has the words of it.
