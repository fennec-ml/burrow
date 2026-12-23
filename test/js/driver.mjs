// A program for MongoDB's driver, with the collections of this package. What each of its steps returns with the driver and a real
// mongod is in driver.txt. They are asked again with
//
//     NODE_PATH=(where `mongodb` is installed)/node_modules node _build/default/test/js/driver.mjs mongodb://127.0.0.1 > test/js/driver.txt

import "./check.mjs";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { Database, EJSON } from "../../npm/index.js";

const when = new Date("2026-03-04T05:06:07.089Z");
const people = [
  { _id: 1, name: "Ada", age: 36, tags: ["a", "b"], address: { city: "London", zip: "N1" }, score: 1.5, at: when, big: 5000000000 },
  { _id: 2, name: "Grace", age: 85, tags: ["b"], address: { city: "New York" }, score: 2, on: true },
  { _id: 3, name: "Tim", age: 17, tags: [], score: null, list: [{ x: 1, y: 2 }, { x: 3, y: 4 }] },
  { _id: 4, name: "Édith", age: 42, tags: ["c", "a"], score: 3.25, list: [{ x: 3, y: 9 }] },
  { _id: "five", name: "bob", age: "old", tags: "a" },
];
const names = (found) => found.project({ name: 1 }).toArray();

// Each goes on with what the one before it has left.
const steps = {
  "insertMany": (c) => c.insertMany(people),
  "insertOne": (c) => c.insertOne({ _id: 6, a: 1 }),
  "insertOne, a duplicate": (c) => c.insertOne({ _id: 6, a: 1 }),
  "insertMany, in order, with a duplicate": (c) => c.insertMany([{ _id: 7 }, { _id: 6 }, { _id: 8 }]),
  "insertMany, in any order, with duplicates": (c) => c.insertMany([{ _id: 8 }, { _id: 6 }, { _id: 9 }, { _id: 7 }], { ordered: false }),
  "insertOne, an array as the _id": (c) => c.insertOne({ _id: [1] }),
  "insertOne, a RegExp as the _id": (c) => c.insertOne({ _id: /a/ }),
  "insertOne, an operator in the _id": (c) => c.insertOne({ _id: { $a: 1 } }),
  "insertOne, odd names": async (c) => [await c.insertOne({ _id: 10, "a.b": 1, $c: 2, "": 3, d: [undefined, null] }), await c.findOne({ _id: 10 })],
  "insertOne, odd numbers": async (c) => [await c.insertOne({ _id: 11, a: -0, b: Infinity, c: 5n, d: 2 ** 53 }), await c.findOne({ _id: 11 })],
  "deleteMany, a range": (c) => c.deleteMany({ _id: { $gte: 6 } }),
  "deleteOne, nothing": (c) => c.deleteOne({ _id: 99 }),

  "find": (c) => c.find().toArray(),
  "find, some": (c) => c.find({ age: { $gt: 20 } }, { sort: { age: -1 }, skip: 1, limit: 1, projection: { name: 1 } }).toArray(),
  "find, a RegExp": (c) => names(c.find({ name: /^[a-z]/i })),
  "find, a RegExp with a flag of JavaScript": (c) => names(c.find({ name: /^é/iu })),
  "find, RegExps in $in": (c) => names(c.find({ name: { $in: [/^A/, "Tim"] } })),
  "find, a RegExp in $regex": (c) => names(c.find({ name: { $regex: /^b/i } })),
  "find, a date": (c) => names(c.find({ at: when })),
  "find, a bigint": (c) => names(c.find({ age: 36n })),
  "find, null": (c) => names(c.find({ score: null })),
  "find, undefined": (c) => names(c.find({ score: undefined })),
  "find, an unknown operator": (c) => c.find({ age: { $foo: 1 } }).toArray(),
  "sort": (c) => names(c.find({}).sort({ age: 1 })),
  "sort, a name": (c) => names(c.find({}).sort("name")),
  "sort, a name and a direction": (c) => names(c.find({}).sort("name", -1)),
  "sort, a name and a word": (c) => names(c.find({}).sort("name", "desc")),
  "sort, pairs": (c) => names(c.find({}).sort([["age", -1], ["name", 1]])),
  "sort, one pair": (c) => names(c.find({}).sort(["age", -1])),
  "sort, names": (c) => names(c.find({}).sort(["tags", "name"])),
  "sort, nothing": (c) => names(c.find({}).sort({})),
  "sort, backwards": (c) => names(c.find({}).sort({ $natural: -1 })),
  "skip and limit": (c) => names(c.find({}).sort({ _id: 1 }).skip(1).limit(2)),
  "skip and limit, 0": (c) => names(c.find({}).skip(0).limit(0)),
  "project": (c) => c.find({}).project({ name: 1, _id: 0 }).toArray(),
  "project, once more": (c) => c.find({}).project({ name: 1 }).project({ age: 1 }).toArray(),
  "project, what was found": (c) => c.find({ "list.x": 3 }).project({ "list.$": 1 }).toArray(),
  "for await": async (c) => { const ids = []; for await (const { _id } of c.find({}).sort({ _id: 1 })) ids.push(_id); return ids; },
  "forEach": async (c) => { const ids = []; await c.find({}).sort({ _id: 1 }).forEach(({ _id }) => { ids.push(_id); }); return ids; },
  "findOne": (c) => c.findOne({ age: { $gt: 40 } }, { sort: { age: 1 }, projection: { _id: 0, name: 1 } }),
  "findOne, nothing": (c) => c.findOne({ _id: 99 }),
  "countDocuments": (c) => c.countDocuments(),
  "countDocuments, some": (c) => c.countDocuments({ tags: "a" }),
  "countDocuments, no more than": (c) => c.countDocuments({}, { limit: 2, skip: 1 }),
  "estimatedDocumentCount": (c) => c.estimatedDocumentCount(),
  "distinct": (c) => c.distinct("tags"),
  "distinct, some": (c) => c.distinct("address.city", { age: { $gt: 1 } }),

  "updateOne": (c) => c.updateOne({ _id: 1 }, { $set: { age: 37 }, $push: { tags: "z" } }),
  "updateOne, the same": (c) => c.updateOne({ _id: 1 }, { $set: { age: 37 } }),
  "updateOne, nothing": (c) => c.updateOne({ _id: 99 }, { $set: { age: 37 } }),
  "updateOne, or insert": async (c) => [await c.updateOne({ _id: 20, k: 1 }, { $set: { a: 1 }, $setOnInsert: { b: 2 } }, { upsert: true }), await c.findOne({ _id: 20 })],
  "updateOne, or insert, once more": (c) => c.updateOne({ _id: 20 }, { $set: { a: 2 } }, { upsert: true }),
  "updateOne, a pipeline": async (c) => [await c.updateOne({ _id: 1 }, [{ $set: { twice: { $multiply: ["$age", 2] } } }]), await c.findOne({ _id: 1 })],
  "updateOne, the element that was found": async (c) => [await c.updateOne({ "list.x": 3 }, { $set: { "list.$.y": 7 } }), await c.findOne({ _id: 3 })],
  "updateOne, the _id": (c) => c.updateOne({ _id: 1 }, { $set: { _id: 100 } }),
  "updateOne, a text by $inc": (c) => c.updateOne({ _id: 1 }, { $inc: { name: 1 } }),
  "updateOne, the same twice": (c) => c.updateOne({ _id: 1 }, { $set: { a: 1 }, $inc: { a: 1 } }),
  "updateMany": (c) => c.updateMany({ age: { $gt: 20 } }, { $inc: { age: 1, n: 1.5 }, $unset: { score: "" } }),
  "updateMany, arrayFilters": async (c) =>
    [await c.updateMany({ list: { $exists: true } }, { $set: { "list.$[e].y": 0 } }, { arrayFilters: [{ "e.x": 3 }] }), await c.find({ "list.y": 0 }).toArray()],
  "updateMany, one that cannot be": (c) => c.updateMany({}, { $inc: { "address.city": 1 } }),
  "replaceOne": async (c) => [await c.replaceOne({ _id: 2 }, { name: "Grace H.", x: { y: [1, { z: 2 }] } }), await c.findOne({ _id: 2 })],
  "replaceOne, another _id": (c) => c.replaceOne({ _id: 2 }, { _id: 3 }),
  "replaceOne, or insert": (c) => c.replaceOne({ _id: 21 }, { a: 1 }, { upsert: true }),
  "findOneAndUpdate": (c) => c.findOneAndUpdate({ _id: 21 }, { $inc: { a: 1 } }),
  "findOneAndUpdate, after": (c) => c.findOneAndUpdate({ _id: 21 }, { $inc: { a: 1 } }, { returnDocument: "after", projection: { _id: 0 } }),
  "findOneAndUpdate, the last": (c) => c.findOneAndUpdate({}, { $set: { last: true } }, { sort: { name: -1 }, projection: { name: 1 } }),
  "findOneAndUpdate, or insert": (c) => c.findOneAndUpdate({ _id: 22 }, { $inc: { a: 1 } }, { upsert: true }),
  "findOneAndUpdate, or insert, after": (c) => c.findOneAndUpdate({ _id: 23 }, { $inc: { a: 1 } }, { upsert: true, returnDocument: "after" }),
  "findOneAndUpdate, nothing": (c) => c.findOneAndUpdate({ _id: 99 }, { $inc: { a: 1 } }),
  "findOneAndReplace": (c) => c.findOneAndReplace({ _id: 23 }, { b: 1 }, { returnDocument: "after" }),
  "findOneAndDelete": (c) => c.findOneAndDelete({ _id: 23 }, { projection: { b: 1 } }),
  "findOneAndDelete, nothing": (c) => c.findOneAndDelete({ _id: 23 }),
  "deleteOne": (c) => c.deleteOne({ _id: 22 }),
  "deleteMany": (c) => c.deleteMany({ _id: { $in: [20, 21, 24] } }),

  "createIndex": (c) => c.createIndex({ name: 1 }),
  "createIndex, a name": (c) => c.createIndex("age"),
  "createIndex, two fields": (c) => c.createIndex({ name: 1, age: -1 }),
  "createIndex, unique": (c) => c.createIndex({ k: 1 }, { unique: true, sparse: true, name: "alone" }),
  "createIndex, unique, but it is not": (c) => c.createIndex({ missing: 1 }, { unique: true }),
  "createIndex, the same": (c) => c.createIndex({ name: 1 }),
  "createIndex, other keys by the same name": (c) => c.createIndex({ zzz: 1 }, { name: "alone" }),
  "createIndex, of no kind": (c) => c.createIndex({ name: "foo" }),
  "createIndex, no keys": (c) => c.createIndex({}),
  "createIndexes": (c) => c.createIndexes([{ key: { a: 1 } }, { key: { b: 1 }, name: "bee", sparse: true }]),
  "indexes": (c) => c.indexes(),
  "insertOne, unique": async (c) => { await c.insertOne({ _id: 40, k: 1 }); return c.insertOne({ _id: 41, k: 1 }); },
  "updateOne, unique": async (c) => { await c.insertOne({ _id: 42, k: 2 }); return c.updateOne({ _id: 42 }, { $set: { k: 1 } }); },
  "dropIndex": async (c) => { await c.dropIndex("bee"); return (await c.indexes()).length; },
  "dropIndex, that of the _id": (c) => c.dropIndex("_id_"),
  "dropIndex, none": async (c) => { await c.dropIndex("none"); return (await c.indexes()).length; },

  "aggregate": (c) => c.aggregate([{ $group: { _id: { $type: "$age" }, n: { $sum: 1 }, average: { $avg: "$age" } } }, { $sort: { _id: 1 } }]).toArray(),
  "aggregate, nothing": (c) => c.aggregate([]).toArray(),
  "aggregate, an unknown stage": (c) => c.aggregate([{ $foo: 1 }]).toArray(),
  "aggregate, for await": async (c) => { const all = []; for await (const one of c.aggregate([{ $sortByCount: "$tags" }, { $sort: { _id: 1 } }])) all.push(one); return all; },
  "$lookup": async (c, db) => {
    await db.collection("orders").insertMany([{ _id: 1, by: 1 }, { _id: 2, by: 1 }, { _id: 3, by: 3 }]);
    return c.aggregate([{ $match: { _id: { $lte: 2 } } }, { $lookup: { from: "orders", localField: "_id", foreignField: "by", as: "orders" } }]).toArray();
  },
  "$lookup, in nothing": (c) => c.aggregate([{ $match: { _id: 1 } }, { $lookup: { from: "none", localField: "_id", foreignField: "by", as: "none" } }]).toArray(),
  "$out": async (c, db) => [await c.aggregate([{ $match: { _id: 1 } }, { $project: { name: 1 } }, { $out: "copy" }]).toArray(), await db.collection("copy").find().toArray()],
  "$merge": async (c, db) => {
    await c.aggregate([{ $match: { _id: { $lte: 3 } } }, { $project: { age: 1 } }, { $merge: { into: "copy" } }]).toArray();
    return db.collection("copy").find().sort({ _id: 1 }).toArray();
  },
};

const run = async (db) => {
  const answers = {};
  for (const [name, step] of Object.entries(steps))
    try {
      answers[name] = EJSON.stringify(await step(db.collection("people"), db), { relaxed: false });
    } catch (error) {
      const { code, insertedCount, insertedIds, writeErrors } = error;
      if (!code) throw error;
      const some = writeErrors && { insertedCount, insertedIds, writeErrors: writeErrors.map(({ index, code }) => ({ index, code })) };
      answers[name] = `refused with ${code}${some ? ` ${EJSON.stringify(some)}` : ""}`;
    }
  return answers;
};

const address = process.argv[2];

if (address) {
  const { MongoClient } = createRequire(import.meta.url)("mongodb");
  const client = await new MongoClient(address).connect();
  const db = client.db("burrow_driver_test");
  await db.dropDatabase();
  const answers = await run(db);
  await db.dropDatabase();
  await client.close();
  for (const [name, answer] of Object.entries(answers)) console.log(`${name}\n=> ${answer}`);
} else {
  const lines = readFileSync(new URL("driver.txt", import.meta.url), "utf8").trimEnd().split("\n");
  const driver = Object.fromEntries(lines.flatMap((line, i) => (i % 2 ? [] : [[line, lines[i + 1].slice(3)]])));
  const answers = await run(new Database());
  for (const name of new Set([...Object.keys(driver), ...Object.keys(answers)]))
    if (answers[name] !== driver[name]) {
      console.error(`${name}\n    driver ${driver[name]}\n    burrow ${answers[name]}`);
      process.exitCode = 1;
    }
}
