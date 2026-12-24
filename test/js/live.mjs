// Whatever is written, what a live query was told is what the query finds.

import { equal, ok, same, test, thrown } from "./check.mjs";
import { Collection, Database } from "../../npm/index.js";

// mulberry32: the same writes in every run
const random = (seed) => (n) => {
  seed = (seed + 0x6d2b79f5) | 0;
  let t = Math.imul(seed ^ (seed >>> 15), 1 | seed);
  t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
  return ((t ^ (t >>> 14)) >>> 0) % n;
};

const queries = [
  [{}, {}],
  [{ a: { $gt: 3 } }, {}],
  [{}, { sort: { a: 1 } }],
  [{ b: { $ne: 2 } }, { sort: { a: -1, b: 1 } }],
  [{}, { sort: { a: 1 }, limit: 4 }],
  [{ a: { $lt: 8 } }, { sort: { b: 1, a: -1 }, limit: 3 }],
  [{}, { sort: { a: 1 }, skip: 2, limit: 3 }],
  [{}, { sort: { a: -1 }, skip: 3 }],
  [{ b: 1 }, { limit: 2 }],
  [{ tags: "x" }, { sort: { tags: 1 } }],
  [{ a: { $gt: 2 } }, { sort: { a: 1 }, projection: { b: 1 } }],
  [{}, { sort: { "in.c": 1 }, limit: 5, projection: { in: 1, _id: 0 } }],
  [{ at: { $near: [0, 0], $maxDistance: 50 } }, {}],
];

/** The same list, kept in three ways by what is told of it. */
const mirrors = (cursor) => {
  const whole = [], fields = [];
  let latest, told = 0;
  const at = (before) => (before === null ? fields.length : fields.findIndex(([id]) => id === before));
  cursor().observe({
    addedAt(doc, i, before) { whole.splice(i, 0, doc); same(before, whole[i + 1]?._id ?? before); },
    changedAt(doc, old, i) { same(old, whole[i]); whole[i] = doc; },
    movedTo(doc, from, to) { whole.splice(to, 0, ...whole.splice(from, 1)); same(whole[to], doc); },
    removedAt(old, i) { same(whole.splice(i, 1), [old]); },
  });
  cursor().observeChanges({
    addedBefore(id, doc, before) { fields.splice(at(before), 0, [id, doc]); },
    changed(id, changes) {
      const doc = fields.find(([other]) => other === id)[1];
      for (const [name, v] of Object.entries(changes)) if (v === undefined) delete doc[name]; else doc[name] = v;
    },
    movedBefore(id, before) { const [row] = fields.splice(fields.findIndex(([other]) => other === id), 1); fields.splice(at(before), 0, row); },
    removed(id) { fields.splice(fields.findIndex(([other]) => other === id), 1); },
  });
  cursor().subscribe((docs) => { latest = docs; told++; });
  return (what) => {
    const found = cursor().fetch();
    same(whole, found, what);
    same(latest, found, what);
    const sorted = (doc) => Object.fromEntries(Object.entries(doc).sort());
    same(fields.map(([, doc]) => sorted(doc)), found.map(({ _id, ...doc }) => sorted(doc)), what);
    return told;
  };
};

const change = (n) =>
  [
    { $set: { a: n(10) } }, { $inc: { a: 1 } }, { $set: { b: n(4) } }, { $unset: { b: 1 } }, { $push: { tags: "xyz"[n(3)] } }, { $pop: { tags: 1 } },
    { $set: { "in.c": n(5) } }, { $set: { at: [n(90), n(90)] } }, { $unset: { a: 1 } }, { $set: { other: n(100) } },
  ][n(10)];

await test("a misspelt function", () => {
  const cursor = new Collection().find();
  for (const nothing of [undefined, {}, { add() {} }]) equal(thrown(() => cursor.observe(nothing)).name, "TypeError");
  cursor.observeChanges({ removed: undefined }).stop();
});

for (let seed = 1; seed <= 5; seed++)
  await test(`random writes ${seed}`, () => {
    const n = random(seed), c = new Collection("c");
    let next = 0;
    const doc = () => ({ _id: `d${next++}`, a: n(10), b: n(4), tags: ["x", "y"].slice(n(3)), in: { c: n(5) }, at: [n(90), n(90)] });
    const some = () => `d${n(next)}`;
    const write = () =>
      [
        () => c.insert(doc()),
        () => c.insertMany([doc(), doc(), doc()]),
        () => c.updateOne({ _id: some() }, change(n)),
        () => c.updateOne({ _id: some() }, change(n)),
        () => c.updateMany({ a: { $gt: n(10) } }, change(n)),
        () => c.replaceOne({ _id: some() }, { a: n(10) }),
        () => c.remove({ _id: some() }),
        () => c.remove({ a: n(10) }),
        () => c.transaction(() => { write(); write(); }),
        () => { try { c.transaction(() => { write(); write(); throw new RangeError("back"); }); } catch (error) { ok(error instanceof RangeError); } },
      ][n(10)]();
    c.insertMany([doc(), doc(), doc(), doc(), doc(), doc()]);
    const checks = queries.map(([selector, options]) => mirrors(() => c.find(selector, options)));
    for (let i = 0; i < 100; i++) {
      write();
      checks.forEach((check, q) => check(`write ${i}, ${JSON.stringify(queries[q])}`));
    }
  });
