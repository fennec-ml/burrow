// The questions of ../conformance, asked of the npm package: of its collections, and of its functions for plain objects. With the
// word "lite" they are asked of the lite edition.

import "./check.mjs";
import { readdirSync, readFileSync } from "node:fs";

const lite = process.argv[2] === "lite";
const { aggregate, applyUpdate, Collection, Database, Double, EJSON, find, matches, project } = await import(lite ? "../../npm/lite/index.js" : "../../npm/index.js");

const recorded = new URL("../conformance/", import.meta.url);
const read = (file) => readFileSync(new URL(file, recorded), "utf8");

// EJSON says whether a number is an int, a long or a double, and the questions are about that too
const typed = (v) => {
  if (Array.isArray(v)) return v.map(typed);
  if (v === null || typeof v !== "object") return v;
  const [name] = Object.keys(v);
  if (name === "$numberDouble") return new Double(v[name]);
  if (name === "$numberLong") return BigInt(v[name]);
  if (["$numberInt", "$oid", "$date", "$numberDecimal", "$binary", "$timestamp", "$minKey", "$maxKey", "$regularExpression", "$code", "$symbol"].includes(name))
    return EJSON.parse(JSON.stringify(v));
  return Object.fromEntries(Object.entries(v).map(([name, v]) => [name, typed(v)]));
};

const topics = new Set(readdirSync(recorded).filter((file) => file.endsWith(".txt")).map((file) => file.slice(0, -4)));

// in memory every collection is there, and what is near needs no index
const onlyOnDisk = (answer) => /"error":\{"\$numberInt":"(26|291)"\}/.test(answer);

const questions = (topic) => {
  topics.delete(topic);
  const lines = read(`${topic}.txt`).split("\n").filter((line) => line && !line.startsWith("#"));
  return lines.flatMap((line, i) => (line.startsWith("=> ") ? [] : [[line, lines[i + 1].slice(3)]]));
};

// the last digits of a sine are anyone's: what is that near to mongod's number is taken for it
const like = (mongod, v) => {
  if (typeof v === "number") return Math.abs(v - mongod) <= 1e-14 * Math.abs(mongod) ? mongod : v;
  if (Array.isArray(v)) return v.map((v, i) => like(mongod?.[i], v));
  return v?.constructor === Object ? Object.fromEntries(Object.entries(v).map(([k, v]) => [k, like(mongod?.[k], v)])) : v;
};
const show = (v) => EJSON.stringify(v, { relaxed: false });
const said = (answer) => {
  try {
    return show(answer());
  } catch (error) {
    if (!error.code) throw error;
    return `refused with ${error.code}`;
  }
};

// What the lite edition does not have: places, schemas, expressions, those that make a field of a projection too, and pipelines. Of
// these it says so, unless something else is wrong with them as well. Beside a.$ a $slice is an expression too.
const kept = (field) => /^(-?[\d.]+|true|false|\{"\$(elemMatch":.*|slice":(-?\d+|\[-?\d+,\d+\]))\})$/.test(JSON.stringify(field));
const beyondLite = ({ q, u, fields = {} }) =>
  /"\$(expr|jsonSchema|geoWithin|within|geoIntersects|near|nearSphere)"/.test(JSON.stringify(q)) || Array.isArray(u) || !Object.values(fields).every(kept) || /\.\$":.*"\$slice"/.test(JSON.stringify(fields));

let asked = 0;
const wrong = [];
const ask = (what, topic, answer, part = (v) => v, suits = () => true) => {
  for (const [question, answered] of questions(topic).filter(([, answer]) => topic !== "nearby" || !onlyOnDisk(answer))) {
    const parsed = JSON.parse(question);
    if (!suits(parsed)) continue;
    asked++;
    const recorded = EJSON.parse(answered, { useBigInt64: true }), theirs = recorded?.error ? null : part(recorded);
    const burrow = said(() => like(theirs, answer(typed(parsed)))), mongod = recorded?.error ? `refused with ${recorded.error}` : show(theirs);
    const missing = lite && burrow === "refused with 224" && beyondLite(parsed);
    if (burrow !== mongod && !missing) wrong.push(`${what}: ${question}\n    mongod ${mongod}\n    burrow ${burrow}`);
  }
};

const documents = Object.fromEntries(Object.entries(JSON.parse(read("documents.json"))).map(([name, docs]) => [name, typed(docs)]));
const db = new Database({ useBigInt64: true });
for (const [name, docs] of Object.entries(documents)) db.collection(name).insertMany(docs);

// ---- finding

const query = (q) => {
  const near = /\$near|\$geoNear/.test(show(q));
  return [q.q ?? {}, { sort: q.sort ?? (near ? undefined : { _id: 1 }), skip: q.skip, limit: q.limit, projection: q.fields }];
};
const found = (q, docs) => (q.fields ? docs : docs.map((doc) => doc._id));

const indexed = (docs, fields) => {
  const c = new Collection("indexed", { useBigInt64: true });
  c.insertMany(docs);
  if (!lite) for (const field of fields) c.createIndex(field);
  return c;
};

// a collection does not sort what it looks up by its _id alone, and may not refuse the sort then; an array knows nothing of that
const inArray = (q) => (Object.keys(q.q ?? {}).join() === "_id" && typeof q.q._id === "number" ? { ...q, sort: {} } : q);

const finding = (topic, name, indexes) => {
  const bare = db.collection(name), quick = indexed(documents[name], indexes);
  ask(`${topic}, bare`, topic, (q) => found(q, bare.find(...query(q)).fetch()));
  ask(`${topic}, with indexes`, topic, (q) => found(q, quick.find(...query(q)).fetch()));
  ask(`${topic}, plain objects`, topic, (q) => found(q, find(documents[name], q.q ?? {}, { ...query(inArray(q))[1], useBigInt64: true })));
};

finding("values", "values", ["a"]);
finding("find", "docs", ["age", "name", "tags", "addr.city", "emails.address", "n"]);
finding("projection", "docs", ["n", "tags", "a.b"]);
finding("sort", "lists", ["a.b", "a.c", "n"]);
ask("places", "geo", (q) => found(q, db.collection("places").find(...query(q)).fetch()));

// the documents come with the question
const numbered = ({ docs }) => docs.map((doc, _id) => ({ _id, ...doc }));
for (const fields of [[], ["a"]])
  ask(`matching, indexes on [${fields}]`, "matching", (q) => {
    const c = indexed(numbered(q), fields);
    return q.key ? c.distinct(q.key, q.q ?? {}) : found(q, c.find(...query(q)).fetch());
  });
ask("matching, plain objects", "matching", (q) => found(q, find(numbered(q), ...query(q))), (v) => v, (q) => !q.key);

for (const c of [db.collection("docs"), indexed(documents.docs, ["age", "tags", "a.b"])]) ask("distinct", "distinct", ({ key, q = {} }) => c.distinct(key, q));

const done = (f) => {
  try {
    f();
    return true;
  } catch (error) {
    return error.code;
  }
};
if (!lite) {
  const refused = ({ indexes, docs = [] }) => {
    const c = new Collection("i");
    return { indexes: indexes.map(({ key, ...options }) => done(() => c.createIndex(key, options))), docs: docs.map((d, _id) => done(() => c.insert({ _id, ...d }))) };
  };
  // what means nothing here is no option of this package
  const others = ["bucketSize", "coarsestIndexedLevel", "default_language", "finestIndexedLevel", "prepareUnique", "storageEngine", "v", "weights"];
  ask("what an index refuses", "indexes", refused, (v) => v, ({ indexes }) => !indexes.some((index) => others.some((name) => name in index)));
}

// ---- changing

const operators = (change) => Array.isArray(change) || Object.keys(change)[0]?.startsWith("$");

const updated = ({ d, q = {}, u, filters, upsert }) => {
  const c = new Collection("one", { useBigInt64: true });
  if (d) c.insert({ _id: 1, ...d });
  const done = c[operators(u) ? "updateOne" : "replaceOne"](q, u, { upsert, arrayFilters: filters });
  return { docs: c.find().fetch(), n: done.matchedCount + done.upsertedCount, nModified: done.modifiedCount };
};
ask("update", "update", updated);

const first = ({ docs }) => docs[0];
ask("update of plain objects", "update", ({ d, q = {}, u, filters, upsert }) => {
  if (!d || !matches(q, { _id: 1, ...d })) return first(updated({ d, q, u, filters, upsert }));
  return applyUpdate({ _id: 1, ...d }, u, { arrayFilters: filters, selector: q, useBigInt64: true });
}, first);

// ---- computing

if (!lite) {
  for (const topic of ["expr", "numbers", "arrays", "strings", "dates"]) ask(topic, topic, (e) => project(documents.one[0], { _id: 0, v: e, t: { $type: e } }, { useBigInt64: true }));
  ask("pipelines", "aggregate", (stages) => db.collection("docs").aggregate(stages).fetch());
  const over = (from, stages) => aggregate(documents[from], stages, { collections: documents, useBigInt64: true });
  ask("pipelines, plain objects", "aggregate", (stages) => over("docs", stages));
  ask("pipelines over documents of their own", "stages", ({ from, ask }) => over(from, ask));
  ask("joins", "joins", ({ from, ask }) => db.collection(from).aggregate(ask).fetch());
  ask("joins, plain objects", "joins", ({ from, ask }) => over(from, ask));

  const places = db.collection("places");
  places.createIndex({ at: "2dsphere" });
  places.createIndex({ p: "2d" });
  ask("from near to far", "nearby", (stages) => places.aggregate(stages).fetch());

  const target = db.collection("target");
  target.createIndex({ k: 1 }, { unique: true, sparse: true });
  ask("$out and $merge", "output", (stages) => {
    target.deleteMany({});
    target.insertMany(documents.target);
    db.collection("docs").aggregate(stages).fetch();
    return target.find({}, { sort: { _id: 1 } }).fetch();
  });
}

// a selector and an update alone say nothing of what a change stream would tell, and only a server has those
topics.delete("changes");
topics.delete("events");
// whole commands of a server, and there are neither texts, collations, time series nor transactions here
for (const topic of ["texts", "collations", "languages", "buckets", "transactions", "specifications", "fusion", "records", "javascript"]) topics.delete(topic);
if (lite) for (const topic of ["indexes", "expr", "numbers", "arrays", "strings", "dates", "aggregate", "stages", "joins", "nearby", "output"]) topics.delete(topic);
if (topics.size) wrong.push(`nobody asks what is in ${[...topics]}`);

if (wrong.length) {
  console.error(`${wrong.length} of ${asked} answers differ from MongoDB's\n  ${wrong.join("\n  ")}`);
  process.exitCode = 1;
}
