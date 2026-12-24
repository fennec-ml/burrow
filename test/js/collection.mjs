// What a collection of the package does, apart from the answers to queries.

import { equal, match, ok, refused, same, test, thrown } from "./check.mjs";
import { Collection, Database, MongoError, ObjectId } from "../../npm/index.js";

const people = [
  { _id: "a", name: "Ada", age: 36, tags: ["x", "y"], in: { city: "London" } },
  { _id: "g", name: "Grace", age: 85, tags: ["y"], in: { city: "New York" } },
  { _id: "e", name: "Edsger", age: 72, tags: [] },
];
const filled = (options) => {
  const c = new Collection("people", options);
  c.insertMany(people);
  return c;
};
const names = (docs) => [...docs].map((doc) => doc.name);

// ---- writing

await test("insert", () => {
  const c = new Collection(), doc = { name: "Ada" };
  const id = c.insert(doc);
  ok(/^[23456789A-HJ-NP-Za-km-z]{17}$/.test(id));
  same(doc, { name: "Ada" });
  same(c.findOne(id), { _id: id, name: "Ada" });
  same(Object.keys(c.findOne(id)), ["_id", "name"]);
  same(c.insertOne({ _id: 1 }), { acknowledged: true, insertedId: 1 });
  same(c.insertMany([{ _id: 2 }, { _id: 3 }]), { acknowledged: true, insertedCount: 2, insertedIds: { 0: 2, 1: 3 } });
  refused(11000, () => c.insert({ _id: 1 }));
  refused(14, () => c.insert("Ada"));
  refused(14, () => c.insertMany({ name: "Ada" }));
});

await test("insertMany where one is refused", () => {
  const twice = [{ _id: 1 }, { _id: 1 }, { _id: 2 }];
  const ordered = new Collection(), all = new Collection();
  const { message, stack, ...first } = thrown(() => ordered.insertMany(twice));
  const taken = { keyPattern: { _id: 1 }, keyValue: { _id: 1 } };
  same(first, { name: "MongoError", code: 11000, ...taken, writeErrors: [{ index: 1, code: 11000, errmsg: message }], insertedCount: 1, insertedIds: { 0: 1 } });
  equal(ordered.countDocuments(), 1);
  same(thrown(() => all.insertMany(twice, { ordered: false })).insertedIds, { 0: 1, 2: 2 });
  equal(all.countDocuments(), 2);
});

await test("the _id of a document that has none", () => {
  const c = new Collection("c", { generateId: () => new ObjectId() });
  ok(c.insert({}) instanceof ObjectId);
  ok(c.upsert({ a: 1 }, { $set: { b: 1 } }).insertedId instanceof ObjectId);
  equal(c.insert({ _id: 5 }), 5);
});

await test("update", () => {
  const c = filled();
  equal(c.update({ age: { $gt: 50 } }, { $inc: { age: 1 } }), 1);
  equal(c.update({ age: { $gt: 50 } }, { $inc: { age: 1 } }, { multi: true }), 2);
  equal(c.update("nobody", { $set: { a: 1 } }), 0);
  equal(c.update("nobody", { $set: { a: 1 } }, { upsert: true }), 1);
  same(c.findOne("nobody"), { _id: "nobody", a: 1 });
  equal(c.update("a", { name: "A" }), 1);
  same(c.findOne("a"), { _id: "a", name: "A" });
  refused(9, () => c.update({}, { name: "A" }, { multi: true }));
  refused(66, () => c.update("a", { $set: { _id: "b" } }));
});

await test("upsert", () => {
  const c = filled();
  same(c.upsert("a", { $set: { age: 1 } }), { numberAffected: 1 });
  same(c.upsert({ _id: "z", in: { city: "Bonn" } }, { $setOnInsert: { age: 1 } }), { numberAffected: 1, insertedId: "z" });
  same(c.findOne("z"), { _id: "z", in: { city: "Bonn" }, age: 1 });
});

await test("updateOne, updateMany and replaceOne", () => {
  const c = filled(), done = (matchedCount, modifiedCount, upsertedId = null) =>
    ({ acknowledged: true, matchedCount, modifiedCount, upsertedCount: upsertedId === null ? 0 : 1, upsertedId });
  same(c.updateOne({}, { $set: { age: 36 } }), done(1, 0));
  same(c.updateOne({}, { $set: { age: 0 } }, { sort: { age: -1 } }), done(1, 1));
  same(names(c.find({ age: 0 })), ["Grace"]);
  same(c.updateMany({}, { $set: { age: 36 } }), done(3, 2));
  same(c.updateMany({ _id: 9 }, { $set: { age: 36 } }, { upsert: true }), done(0, 0, 9));
  same(c.updateOne("a", { $set: { "tags.$[t]": "Y" } }, { arrayFilters: [{ t: "y" }] }), done(1, 1));
  same(c.updateOne("a", [{ $set: { born: { $subtract: [2026, "$age"] } } }]), done(1, 1));
  same(c.findOne("a"), { ...people[0], tags: ["x", "Y"], born: 1990 });
  same(c.replaceOne({ _id: "a" }, { name: "A" }), done(1, 1));
  same(c.replaceOne({ _id: "b" }, { name: "B" }, { upsert: true }), done(0, 0, "b"));
  refused(9, () => c.updateOne({}, { name: "A" }));
  refused(9, () => c.replaceOne({}, { $set: { name: "A" } }));
  refused(9, () => c.updateMany({}, {}));
});

await test("findOneAndUpdate, findOneAndReplace and findOneAndDelete", () => {
  const c = filled(), older = { $inc: { age: 1 } };
  equal(c.findOneAndUpdate("a", older).age, 36);
  equal(c.findOneAndUpdate("a", older, { returnDocument: "after" }).age, 38);
  same(c.findOneAndUpdate({}, older, { sort: { age: -1 }, projection: { age: 1, _id: 0 } }), { age: 85 });
  equal(c.findOneAndUpdate("nobody", older), null);
  equal(c.findOneAndUpdate("new", older, { upsert: true }), null);
  same(c.findOneAndUpdate("newer", older, { upsert: true, returnDocument: "after" }), { _id: "newer", age: 1 });
  same(c.findOneAndReplace("e", { name: "E" }, { returnDocument: "after" }), { _id: "e", name: "E" });
  same(c.findOneAndDelete({ age: 1 }, { sort: { _id: -1 }, projection: { _id: 1 } }), { _id: "newer" });
  equal(c.findOneAndDelete("nobody"), null);
  same(c.findOneAndUpdate({ tags: "y" }, older, { projection: { "tags.$": 1 } }), { _id: "a", tags: ["y"] });
});

await test("remove, deleteOne and deleteMany", () => {
  const c = filled();
  equal(c.remove("a"), 1);
  same(c.deleteOne({}), { acknowledged: true, deletedCount: 1 });
  same(c.deleteMany({}), { acknowledged: true, deletedCount: 1 });
  equal(c.remove({}), 0);
});

// ---- reading

await test("a mistake finds nothing", () => {
  const c = filled();
  equal(c.find().count(), 3);
  equal(c.find({}).count(), 3);
  for (const nothing of [undefined, null, { _id: undefined }, { nmae: "Ada" }]) {
    equal(c.find(nothing).count(), 0);
    equal(c.findOne(nothing), null);
    equal(c.countDocuments(nothing), 0);
    equal(c.remove(nothing), 0);
    equal(c.update(nothing, { $set: { age: 0 } }), 0);
  }
  refused(14, () => c.find(true));
  refused(14, () => c.find((person) => person.age > 40));
  refused(6108304, () => c.find({ $where: "true" }));
});

await test("a cursor", () => {
  const c = filled(), cursor = c.find({}, { sort: { age: 1 } });
  same(names(cursor), ["Ada", "Edsger", "Grace"]);
  same(cursor.map((doc, i, all) => [doc.age, i, all === cursor]), [[36, 0, true], [72, 1, true], [85, 2, true]]);
  const seen = [];
  cursor.forEach(function (doc) { this.push(doc._id); }, seen);
  same(seen, ["a", "e", "g"]);
  same(cursor.toArray(), cursor.fetch());
  equal(cursor.count(), 3);
  c.insert({ name: "Alan", age: 41 });
  same(names(cursor), ["Ada", "Alan", "Edsger", "Grace"]);
  same(names(cursor.sort("age", "desc").skip(1).limit(2)), ["Edsger", "Alan"]);
  equal(cursor.count(), 2);
  same(c.find("a").project({ name: 1 }).fetch(), [{ _id: "a", name: "Ada" }]);
});

await test("ways to sort", () => {
  const c = filled();
  for (const sort of [{ age: -1 }, { age: "desc" }, ["age", "descending"], [["age", "desc"], ["name", "asc"]], [["age", -1]], new Map([["age", -1]])])
    same(names(c.find({}, { sort })), ["Grace", "Edsger", "Ada"]);
  for (const sort of ["name", ["name"], ["name", "age"], { name: 1 }]) same(names(c.find({}, { sort })), ["Ada", "Edsger", "Grace"]);
});

await test("counting and distinct", () => {
  const c = filled();
  equal(c.countDocuments({ age: { $gt: 40 } }), 2);
  equal(c.countDocuments({}, { skip: 2 }), 1);
  equal(c.countDocuments({}, { limit: 2 }), 2);
  equal(c.estimatedDocumentCount(), 3);
  same(c.distinct("tags"), ["x", "y"]);
  same(c.distinct("name", { age: { $lt: 80 } }), ["Ada", "Edsger"]);
});

await test("nothing is shared with the inside", () => {
  const c = new Collection(), doc = { _id: 1, a: [{ b: 1 }], at: new Date(0), bytes: new Uint8Array([1]) };
  c.insert(doc);
  const change = (d) => { d.a[0].b = 9; d.at.setTime(9); d.bytes[0] = 9; };
  change(doc);
  change(c.findOne(1));
  change(c.find().fetch()[0]);
  c.find().subscribe(([d]) => change(d));
  same(c.findOne(1), { _id: 1, a: [{ b: 1 }], at: new Date(0), bytes: new Uint8Array([1]) });
});

// ---- options

await test("an unknown option", () => {
  const c = filled();
  refused(72, () => c.find({}, { srot: { age: 1 } }));
  refused(72, () => c.updateOne({}, { $set: { a: 1 } }, { hint: "a_1" }));
  refused(72, () => c.insertMany([], { session: {} }));
  refused(72, () => c.createIndex("a", { weights: { a: 1 } }));
  refused(67, () => c.createIndex({ a: "text" }));
  refused(72, () => new Collection("c", { idGeneration: "MONGO" }));
  equal(c.find({}, { sort: undefined, projection: null, limit: 0 }).count(), 3);
  refused(2, () => c.find({}, { limit: -1 }));
  refused(14, () => c.find({}, { skip: "1" }));
});

await test("a validator", () => {
  const c = new Collection("c", { validator: { $jsonSchema: { required: ["name"], properties: { age: { minimum: 0 } } } } });
  c.insert({ _id: 1, name: "Ada" });
  refused(121, () => c.insert({ age: 1 }));
  refused(121, () => c.update(1, { $set: { age: -1 } }));
});

// ---- indexes

await test("indexes", () => {
  const c = filled();
  equal(c.createIndex("name", { unique: true }), "name_1");
  equal(c.createIndex({ age: -1, "in.city": 1 }), "age_-1_in.city_1");
  same(c.createIndexes([{ key: { tags: 1 }, name: "t" }, { key: { _id: 1 } }]), ["t", "_id_1"]);
  same(c.indexes().map((index) => index.name).sort(), ["_id_", "age_-1_in.city_1", "name_1", "t"]);
  refused(11000, () => c.insert({ name: "Ada" }));
  refused(11000, () => c.update("g", { $set: { name: "Ada" } }));
  equal(c.findOne("g").name, "Grace");
  c.dropIndex("name_1");
  c.insert({ name: "Ada" });
  refused(11000, () => c.createIndex("name", { unique: true }));
  refused(72, () => c.dropIndex("_id_"));
});

await test("which key is taken", () => {
  const c = new Collection(), id = new ObjectId();
  c.createIndex({ shop: 1, "tags.name": -1 }, { unique: true });
  c.insert({ _id: 1, shop: id, tags: [{ name: "a" }, { name: "b" }] });
  const { keyPattern, keyValue } = thrown(() => c.insert({ shop: id, tags: [{ name: "c" }, { name: "b" }] }));
  same([keyPattern, keyValue], [{ shop: 1, "tags.name": -1 }, { shop: id, "tags.name": "b" }]);
  ok(!("keyPattern" in thrown(() => c.find({ $nope: 1 }))));
});

await test("what an index is used for", () => {
  const c = new Collection();
  for (let i = 0; i < 100; i++) c.insert({ _id: i, n: (i * 37) % 100 });
  const plan = (...query) => c.find(...query).explain().queryPlanner.winningPlan;
  equal(plan({ n: 5 }).stage, "COLLSCAN");
  equal(plan({ _id: 5 }).stage, "IDHACK");
  c.createIndex("n", { background: true });
  const uses = (index, ...query) => ok(JSON.stringify(plan(...query)).includes(`"indexName":"${index}"`), JSON.stringify(plan(...query)));
  uses("n_1", { n: { $gte: 5, $lt: 8 } });
  uses("n_1", {}, { sort: { n: -1 }, limit: 3 });
  same(c.find({ n: { $gte: 5, $lt: 8 } }, { sort: { n: 1 }, projection: { _id: 0, n: 1 } }).fetch(), [{ n: 5 }, { n: 6 }, { n: 7 }]);
});

await test("an index on every path", () => {
  const c = new Collection();
  for (let i = 0; i < 100; i++) c.insert({ _id: i, kind: i % 3, has: { ["size" + (i % 7)]: i, tags: ["t" + (i % 5)] } });
  const stage = (selector) => c.find(selector).explain().queryPlanner.winningPlan.stage;
  equal(c.createIndex({ "$**": 1 }, { wildcardProjection: { has: 1 } }), "$**_1");
  same([{ "has.size3": { $gt: 80 } }, { "has.tags": "t4" }, { kind: 1 }].map(stage), ["IXSCAN", "IXSCAN", "COLLSCAN"]);
  same([c.find({ "has.size3": { $gt: 80 } }).fetch().map((d) => d._id), c.find({ "has.tags": "t4" }).count()], [[87, 94], 20]);
  same(c.indexes()[1].wildcardProjection, { has: 1 });
  refused(67, () => c.createIndex({ "$**": 1 }, { unique: true, name: "u" }));
});

// ---- several collections

await test("a database", () => {
  const db = new Database(), books = db.collection("books"), authors = db.collection("authors");
  authors.insertMany([{ _id: 1, name: "Ada" }, { _id: 2, name: "Grace" }]);
  books.insertMany([{ _id: 1, by: 1 }, { _id: 2, by: 1 }]);
  const lookup = [{ $sort: { _id: 1 } }, { $lookup: { from: "authors", localField: "by", foreignField: "_id", as: "by" } }, { $set: { by: "$by.name" } }];
  same(books.aggregate(lookup).toArray(), [{ _id: 1, by: ["Ada"] }, { _id: 2, by: ["Ada"] }]);
  const told = [];
  db.collection("counted").find().subscribe((docs) => told.push(docs));
  books.aggregate([{ $group: { _id: "$by", n: { $sum: 1 } } }, { $merge: "counted" }]).toArray();
  same(told, [[], [{ _id: 1, n: 2 }]]);
  same(db.collection("counted").find().fetch(), [{ _id: 1, n: 2 }]);
  refused(26, () => filled().aggregate([{ $lookup: { from: "b", localField: "b", foreignField: "_id", as: "b" } }]).fetch());
  same(filled().aggregate([{ $match: { age: 36 } }, { $unionWith: { coll: "people", pipeline: [{ $match: { age: 72 } }] } }]).map((p) => p.name), ["Ada", "Edsger"]);
});

await test("the options of a collection in a database", () => {
  const db = new Database({ useBigInt64: true });
  db.collection("a").insert({ _id: 1n });
  equal(db.collection("a").findOne()._id, 1n);
  equal(db.collection("a", { useBigInt64: false }).findOne()._id, 1);
  equal(db.collection("a", { generateId: () => "mine" }).insert({}), "mine");
});

// ---- live queries. Their contents are tested in live.mjs

await test("subscribe tells once for each write", () => {
  const c = filled(), told = [];
  const stop = c.find({ age: { $gt: 40 } }, { sort: { age: 1 } }).subscribe((docs) => told.push(docs));
  same(told.map(names), [["Edsger", "Grace"]]);
  c.updateMany({}, { $inc: { age: 10 } });
  equal(told.length, 2);
  c.insert({ name: "too young", age: 1 });
  c.update("g", { $set: { age: 95 } });
  equal(told.length, 2);
  c.insertMany([{ name: "Alan", age: 41 }, { name: "Barbara", age: 68 }]);
  same(names(told[2]), ["Alan", "Ada", "Barbara", "Edsger", "Grace"]);
  equal(told[2][4], told[1][2]); // a document that is as before is the same object
  stop();
  c.remove({});
  equal(told.length, 3);
});

await test("observers can have a state of their own", () => {
  class Log { lines = []; added(doc) { this.lines.push(`+${doc.name}`); } removed(doc) { this.lines.push(`-${doc.name}`); } }
  const c = filled(), log = new Log(), handle = c.find({ age: { $lt: 80 } }).observe(log);
  c.remove("e");
  handle.stop();
  c.remove("a");
  same(log.lines, ["+Ada", "+Edsger", "-Edsger"]);
});

await test("observeChanges tells of fields", () => {
  const c = filled(), told = [];
  c.find({}, { projection: { tags: 0, in: 0 } }).observeChanges({ added: (id, fields) => told.push([id, fields]), changed: (id, fields) => told.push([id, fields]) });
  told.length = 0;
  c.update("a", { $set: { age: 37 }, $unset: { name: 1 } });
  c.update("a", { $set: { tags: [] } });
  c.insert({ _id: "n", name: "Niklaus" });
  same(told, [["a", { age: 37, name: undefined }], ["n", { name: "Niklaus" }]]);
});

await test("a listener that writes, and one that fails", async () => {
  const c = filled(), counts = [];
  const errors = [], listeners = process.listeners("uncaughtException");
  process.removeAllListeners("uncaughtException").on("uncaughtException", (error) => errors.push(error.message));
  c.find({ name: "Ada" }).subscribe(([ada]) => { if (ada.age < 40) c.update("a", { $inc: { age: 1 } }); });
  c.find().observe({ added(doc) { if (doc._id === "new") throw new Error("mine"); } });
  c.find().subscribe((docs) => counts.push(docs.length));
  equal(c.findOne("a").age, 40);
  equal(c.insert({ _id: "new" }), "new");
  same(counts, [3, 4]);
  await new Promise((resolve) => setTimeout(resolve));
  process.removeAllListeners("uncaughtException");
  for (const listener of listeners) process.on("uncaughtException", listener);
  same(errors, ["mine"]);
  equal(thrown(() => c.find().observe({ added() { throw new Error("at once"); } })).message, "at once");
});

await test("Meteor's Tracker", () => {
  // as small as it can be: a computation that runs again when what it read has changed
  let current;
  class Dependency {
    of = new Set();
    depend() { if (current) this.of.add(current); }
    changed() { for (const computation of this.of) computation.invalidate(); }
  }
  const tracker = { get active() { return !!current; }, Dependency, onInvalidate: (f) => current.ends.push(f) };
  const autorun = (f) => {
    const run = () => {
      const computation = { ends: [], invalidate() { if (!this.over) { this.over = true; this.ends.forEach((end) => end()); run(); } } };
      current = computation;
      try { f(); } finally { current = undefined; }
    };
    run();
  };
  const c = filled({ tracker }), seen = [], once = [];
  autorun(() => seen.push(c.find({ age: { $gt: 40 } }).count()));
  autorun(() => once.push(c.find({}, { reactive: false }).count()));
  c.insert({ age: 1 });
  c.insert({ age: 50 });
  c.remove("g");
  same([seen, once], [[2, 3, 2], [3]]);
});

// ---- transactions

await test("a transaction", () => {
  const db = new Database(), a = db.collection("a"), b = db.collection("b"), told = [];
  a.insert({ _id: 1, n: 1 });
  a.find().subscribe((docs) => told.push(["a", docs.length]));
  b.find().subscribe((docs) => told.push(["b", docs.length]));
  told.length = 0;
  equal(db.transaction(() => { a.insert({ _id: 2 }); b.insert({ _id: 1 }); b.insert({ _id: 2 }); same(told, []); return "done"; }), "done");
  same(told, [["a", 2], ["b", 2]]);
  told.length = 0;
  const failed = thrown(() => db.transaction(() => { a.remove({}); db.collection("new").insert({}); b.insert({ _id: 1 }); }));
  ok(failed instanceof MongoError && failed.code === 11000);
  same([a.countDocuments(), b.countDocuments(), db.collection("new").countDocuments(), told], [2, 2, 0, []]);
  a.transaction(() => { a.insert({ _id: 3 }); thrown(() => a.transaction(() => { a.insert({ _id: 4 }); throw new Error("only the inner one"); })); });
  same(a.distinct("_id"), [1, 2, 3]);
});

await test("a transaction that would go on after it is over", async () => {
  const db = new Database(), a = db.collection("a");
  let begun = 0;
  const later = async () => { begun++; a.insert({ _id: 1 }); await null; a.insert({ _id: 2 }); };
  for (const work of [later, later.bind(null)]) match(thrown(() => db.transaction(work)).message, /cannot be async\. Await what it needs before/);
  same([begun, a.countDocuments()], [0, 0]);
  let end;
  const error = thrown(() => a.transaction(() => (end = later())));
  ok(error instanceof TypeError);
  match(error.message, /returned a promise\. Nothing of it has happened/);
  equal(a.countDocuments(), 0);
  await end;
  same(a.distinct("_id"), [2]);
});
