// How long things take here and with mingo, which comes over the network: `dune build @test/js/speed`.
//
// It is the time of the processor, and the best of many rounds, so that other programs disturb it little.

import { execFileSync } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { aggregate, Collection, matcher } from "../../npm/index.js";

const project = mkdtempSync(join(tmpdir(), "burrow-speed-"));
process.on("exit", () => rmSync(project, { recursive: true }));
execFileSync("npm", ["install", "--no-audit", "--no-fund", "--loglevel=error", "mingo"], { cwd: project });
const mingo = createRequire(join(project, "here.js"))("mingo");

const cities = ["Berlin", "Hamburg", "Köln", "Leipzig", "Essen", "Bremen", "Dresden", "Münster"], many = 10_000;
const docs = Array.from({ length: many }, (_, i) => {
  const n = (i * 7919) % many;
  return {
    _id: `p${i}`, name: `Person ${n}`, age: 18 + (n % 70), city: cities[n % 8], score: n / 100, active: n % 3 === 0, tags: [`t${n % 50}`, `t${n % 7}`],
    address: { street: `Street ${n % 1000}`, zip: String(10000 + n * 8), country: "DE" }, createdAt: new Date(1.7e12 + n * 1e7),
  };
});

const filled = () => {
  const c = new Collection();
  c.insertMany(docs);
  return c;
};
const people = filled(), found = (selector) => new mingo.Query(selector).find(docs);
const some = { age: { $gte: 30, $lt: 50 }, city: "Berlin" }, nested = { $or: [{ "address.zip": { $gt: "80000" } }, { tags: { $in: ["t1", "t2"] } }] };
const groups = [{ $match: { active: true } }, { $group: { _id: "$city", n: { $sum: 1 }, average: { $avg: "$score" } } }, { $sort: { n: -1 } }];
const by = { age: -1, name: 1 };
const changing = (options) => {
  const c = filled();
  let told = 0, round = 0;
  if (options) c.find({ active: true }, options).subscribe(() => told++);
  return () => {
    round++;
    for (let i = 0; i < 1000; i++) c.updateOne({ _id: `p${i * 7}` }, { $set: { score: (i * 31 + round) % 100 } });
  };
};

const rows = [
  ["look at every document for two fields", () => people.find(some).fetch(), () => found(some).all()],
  ["the same as a filter of plain objects", () => docs.filter(matcher(some)), () => { const query = new mingo.Query(some); return docs.filter((doc) => query.test(doc)); }],
  ["`$or` with a nested field and an array", () => people.find(nested).count(), () => found(nested).all().length],
  ["the first 20 of all, sorted by two fields", () => people.find({}, { sort: by, limit: 20 }).fetch(), () => found({}).sort(by).limit(20).all()],
  ["all of them, sorted by a date", () => people.find({}, { sort: { createdAt: 1 } }).fetch(), () => found({}).sort({ createdAt: 1 }).all()],
  ["`$match`, `$group` and `$sort`", () => people.aggregate(groups).fetch(), () => new mingo.Aggregator(groups).run(docs)],
  ["the same on plain objects", () => aggregate(docs, groups), () => new mingo.Aggregator(groups).run(docs)],
  ["insert all of them", filled],
  ["find 1000 by their `_id`", () => { for (let i = 0; i < 1000; i++) people.findOne(`p${i * 7}`); }],
  ["update 1000 by their `_id`", changing()],
  ["the same with a live query of the first 20", changing({ sort: { score: -1 }, limit: 20 })],
];

const spent = () => { const { user, system } = process.cpuUsage(); return (user + system) / 1000; };
const best = (f) => {
  let least = Infinity;
  for (let round = 0; round < 30; round++) {
    const from = spent();
    f();
    least = Math.min(least, spent() - from);
  }
  return least.toFixed(1);
};
console.log(`| ${many} documents, ms | burrow | mingo |\n|---|--:|--:|`);
for (const [what, ours, theirs] of rows) console.log(`| ${what} | ${best(ours)} | ${theirs ? best(theirs) : ""} |`);
