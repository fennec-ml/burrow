// JavaScript's stack is short, and OCaml's own is not: what makes a call for each of many elements works everywhere but here.
// So this runs with a stack that is shorter still, see the rule in `dune`.

import { equal, same, test } from "./check.mjs";
import { aggregate, applyUpdate, Collection, compare, Database, EJSON, find, matches, project, sort } from "../../npm/index.js";

const many = 2000;
const each = (f) => Array.from({ length: many }, (_, i) => f(i));
const numbers = each((i) => i), mixed = each((i) => (i * 7919) % 100_003), pairs = each((i) => [i, i + 1]);
const objects = each((i) => ({ k: `k${i}`, v: i })), wide = Object.fromEntries(each((i) => [`k${i}`, i])), long = "ab".repeat(many);
const docs = each((i) => ({ _id: i, n: mixed[i], g: i % 7, one: 1 }));
const filled = (...indexes) => {
  const c = new Collection();
  c.insertMany(docs);
  for (const index of indexes) c.createIndex(index);
  return c;
};

await test("values", () => {
  same(EJSON.parse(EJSON.stringify([numbers, wide, long])), [numbers, wide, long]);
  same(EJSON.clone([numbers, wide]), [numbers, wide]);
  equal(compare(numbers, [...numbers]), 0);
  equal(sort(docs, { n: 1 }).length, many);
  equal(sort([{ a: mixed }, { a: numbers }], { a: -1 }).length, 2);
  equal(find(docs, {}, { sort: { n: 1 }, limit: many - 1 }).length, many - 1);
});

await test("selectors", () => {
  const doc = { a: numbers, o: objects, s: long, ...wide };
  for (const selector of [
    { a: { $in: mixed } }, { a: { $nin: [-1] } }, { b: { $nin: mixed } }, { a: { $all: numbers } }, { a: { $size: many } }, { a: { $not: { $in: [-1] } } },
    { $and: each((i) => ({ k0: { $lte: i } })) }, { $or: each((i) => ({ k0: i + 1 })).concat({ k0: 0 }) }, { $nor: each((i) => ({ b: i })) }, wide,
    { "o.v": many - 1 }, { o: { $elemMatch: { v: many - 1 } } }, { s: /^(ab)*$/ }, { s: /b$/ }, { s: { $in: each((i) => new RegExp(`^x${i}`)).concat(/^ab/) } },
    { $jsonSchema: { required: Object.keys(wide), properties: { a: { items: { type: "number" }, uniqueItems: true } } } },
  ]) equal(matches(selector, doc), true, JSON.stringify(selector).slice(0, 100));
  equal(Object.keys(project(wide, Object.fromEntries(each((i) => [`k${i}`, 1])))).length, many);
  equal(project({ a: numbers }, { a: { $slice: 1 - many } }).a.length, many - 1);
});

await test("updates", () => {
  for (const [doc, update, length] of [
    [{}, { $set: { a: numbers, ...wide } }, many], [{ a: numbers, ...wide }, { $unset: wide }, many], [{ a: numbers, ...wide }, { $inc: wide }, many],
    [{ a: numbers }, { $push: { a: { $each: mixed, $sort: -1, $slice: many } } }, many], [{ a: numbers }, { $addToSet: { a: { $each: numbers } } }, many],
    [{ a: numbers }, { $pull: { a: { $gt: 5 } } }, 6], [{ a: numbers }, { $pullAll: { a: numbers } }, 0], [{ a: numbers }, { $inc: { "a.$[]": 1 } }, many],
    [{ a: objects }, { $set: { [`a.${many - 1}.v`]: 0 } }, many],
  ]) equal(applyUpdate(doc, update).a.length, length, JSON.stringify(update).slice(0, 100));
});

await test("expressions", () => {
  const doc = { a: numbers, m: mixed, o: objects, w: wide, s: long }, both = ["$a", "$m"], input = "$a";
  const lists = { $map: { input, in: { $add: ["$$this", 1] } }, $filter: { input, cond: { $gte: ["$$this", 0] } }, $sortArray: { input, sortBy: -1 }, $firstN: { input, n: many }, $maxN: { input, n: many }, $reverseArray: input, $slice: [input, many], $zip: { inputs: both }, $range: [0, many], $objectToArray: "$w" };
  for (const [name, operand] of Object.entries(lists)) equal(aggregate([doc], [{ $project: { x: { $size: { [name]: operand } } } }])[0].x, many, name);
  const others = {
    $reduce: { input, initialValue: 0, in: { $add: ["$$value", "$$this"] } }, $concatArrays: pairs, $setUnion: pairs, $setIntersection: both, $setDifference: both, $setEquals: both, $setIsSubset: both, $zip: { inputs: pairs },
    $arrayToObject: "$o", $split: ["$s", "a"], $replaceAll: { input: "$s", find: "a", replacement: "b" }, $regexFindAll: { input: "$s", regex: "a" }, $trim: { input: "$s", chars: "ab" }, $concat: Object.keys(wide), $add: numbers, $mergeObjects: ["$w", "$w"],
    $switch: { branches: each((i) => ({ case: { $eq: [input, i] }, then: i })), default: 0 }, $let: { vars: wide, in: "$$k5" }, $avg: input, $median: { input, method: "approximate" }, $convert: { input, to: "string" }, $bsonSize: "$$ROOT", $toHashedIndexKey: input,
  };
  for (const [name, operand] of Object.entries(others)) equal(aggregate([doc], [{ $project: { x: { [name]: operand } } }]).length, 1, name);
});

await test("pipelines", () => {
  const counts = [
    [many, { $group: { _id: "$n" } }], [many, { $sortByCount: "$n" }], [many, { $bucketAuto: { groupBy: "$n", buckets: many } }], [many, { $bucket: { groupBy: "$_id", boundaries: [...numbers, many] } }], [many, { $sample: { size: many } }],
    [1, { $group: { _id: null, a: { $push: "$n" }, s: { $addToSet: "$n" }, t: { $topN: { sortBy: { n: 1 }, output: "$n", n: many } } } }], [0, { $unwind: "$none" }], [0, { $redact: "$$PRUNE" }], [0, { $match: { n: -1 } }],
    [many, { $densify: { field: "one", partitionByFields: ["_id"], range: { step: 1, bounds: "full" } } }], [many, { $fill: { partitionByFields: ["_id"], sortBy: { n: 1 }, output: { z: { method: "locf" } } } }],
    [many, { $setWindowFields: { sortBy: { n: 1 }, output: { r: { $rank: {} }, s: { $sum: "$n", window: { documents: ["unbounded", "current"] } }, d: { $push: "$g", window: { range: [-10, 10] } } } } }],
  ];
  for (const [count, stage] of counts) equal(aggregate(docs, [stage]).length, count, Object.keys(stage)[0]);
  equal(aggregate([{ a: numbers }], [{ $unwind: "$a" }]).length, many);
  const db = new Database(), a = db.collection("a"), b = db.collection("b");
  a.insertMany(docs);
  a.aggregate([{ $out: "b" }]).fetch();
  equal(a.aggregate([{ $merge: "b" }]).fetch().length, 0);
  equal(b.aggregate([{ $limit: 1 }, { $lookup: { from: "a", localField: "one", foreignField: "one", as: "x" } }, { $unwind: "$x" }, { $unionWith: "b" }]).fetch().length, 2 * many);
});

await test("collections", () => {
  const none = each((i) => i + 0.5);
  for (const c of [filled(), filled("n", { g: 1, n: 1 })]) {
    const count = (selector, options) => c.find(selector, options).fetch().length;
    equal(count({ n: { $in: mixed } }, { sort: { n: 1 } }), many);
    equal(count({ n: { $nin: mixed } }), 0);
    equal(count({ n: { $in: none } }), 0);
    equal(count({ g: { $in: [...none, 1, 2] } }, { sort: { n: -1 }, limit: 5 }), 5);
    equal(count({ _id: { $in: numbers } }, { sort: { _id: -1 } }), many);
    equal(count({ $or: each((i) => ({ _id: i })) }), many);
    equal(count({}, { sort: { g: 1 } }), many);
    equal(c.distinct("n").length, many);
    let last;
    const stop = c.find({ g: 1 }, { sort: { n: 1 } }).subscribe((docs) => (last = docs.length));
    equal(c.updateMany({}, { $set: { g: 1 } }).modifiedCount, docs.filter((d) => d.g !== 1).length);
    equal(last, many);
    equal(c.deleteMany({ n: { $gte: 0 } }).deletedCount, many);
    equal(last, 0);
    stop();
  }
  const c = new Collection();
  c.createIndex("a");
  c.insert({ _id: 1, a: mixed });
  equal(c.find({ a: mixed[5] }).count(), 1);
});
