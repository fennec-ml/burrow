// The questions of ../conformance, asked of the npm package: of its collections, and of its functions for plain objects. With the
// word "lite" they are asked of the lite edition.

import { readFileSync } from "node:fs";

const lite = process.argv[2] === "lite";
const { aggregate, applyUpdate, Collection, Database, Double, EJSON, find, matches, project } = await import(lite ? "../../npm/lite/index.js" : "../../npm/index.js");

const read = (file) => readFileSync(new URL(`../conformance/${file}`, import.meta.url), "utf8");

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

const questions = (topic) => {
  const lines = read(`${topic}.txt`).split("\n").filter((line) => line && !line.startsWith("#"));
  return lines.flatMap((line, i) => (line.startsWith("=> ") ? [] : [[line, lines[i + 1].slice(3)]]));
};

// the last digits of a sine are anyone's
const rounded = (v) => (typeof v === "number" ? +v.toPrecision(14) : Array.isArray(v) ? v.map(rounded) : v?.constructor === Object ? Object.fromEntries(Object.entries(v).map(([k, v]) => [k, rounded(v)])) : v);
const show = (v) => EJSON.stringify(rounded(v), { relaxed: false });
const expected = (answer, part) => {
  const v = EJSON.parse(answer, { useBigInt64: true });
  return v?.error ? `refused with ${v.error}` : show(part(v));
};
const said = (answer) => {
  try {
    return show(answer());
  } catch (error) {
    if (!error.code) throw error;
    return `refused with ${error.code}`;
  }
};

// What the lite edition does not have: expressions, those that make a field of a projection too, and pipelines. Of these it says
// so, unless something else is wrong with them as well. Beside a.$ a $slice is an expression too.
const kept = (field) => /^(-?[\d.]+|true|false|\{"\$(elemMatch":.*|slice":(-?\d+|\[-?\d+,\d+\]))\})$/.test(JSON.stringify(field));
const beyondLite = ({ q, u, fields = {} }) =>
  /"\$expr"/.test(JSON.stringify(q)) || Array.isArray(u) || !Object.values(fields).every(kept) || /\.\$":.*"\$slice"/.test(JSON.stringify(fields));

let asked = 0;
const wrong = [];
const ask = (what, topic, answer, part = (v) => v) => {
  for (const [question, answered] of questions(topic)) {
    asked++;
    const parsed = JSON.parse(question), burrow = said(() => answer(typed(parsed))), mongod = expected(answered, part);
    const missing = lite && burrow === "refused with 224" && beyondLite(parsed);
    if (burrow !== mongod && !missing) wrong.push(`${what}: ${question}\n    mongod ${mongod}\n    burrow ${burrow}`);
  }
};

const documents = Object.fromEntries(Object.entries(JSON.parse(read("documents.json"))).map(([name, docs]) => [name, typed(docs)]));
const db = new Database({ useBigInt64: true });
for (const name of ["docs", "others", "values", "places", "lists"]) db.collection(name).insertMany(documents[name]);

// ---- finding

const query = (q) => {
  const near = /\$near|\$geoNear/.test(show(q));
  return [q.q ?? {}, { sort: q.sort ?? (near ? undefined : { _id: 1 }), skip: q.skip, limit: q.limit, projection: q.fields }];
};
const found = (q, docs) => (q.fields ? docs : docs.map((doc) => doc._id));

const indexed = (name, fields) => {
  const c = new Collection(name, { useBigInt64: true });
  c.insertMany(documents[name]);
  for (const field of fields) c.createIndex(field);
  return c;
};

const finding = (topic, name, indexes) => {
  const bare = db.collection(name), quick = indexed(name, indexes);
  ask(`${topic}, bare`, topic, (q) => found(q, bare.find(...query(q)).fetch()));
  ask(`${topic}, with indexes`, topic, (q) => found(q, quick.find(...query(q)).fetch()));
  ask(`${topic}, plain objects`, topic, (q) => found(q, find(documents[name], q.q ?? {}, { ...query(q)[1], useBigInt64: true })));
};

finding("values", "values", ["a"]);
finding("find", "docs", ["age", "name", "tags", "addr.city", "emails.address", "n"]);
finding("projection", "docs", ["n", "tags", "a.b"]);
finding("sort", "lists", ["a.b", "a.c", "n"]);
ask("places", "geo", (q) => found(q, db.collection("places").find(...query(q)).fetch()));
for (const c of [db.collection("docs"), indexed("docs", ["age", "tags", "a.b"])]) ask("distinct", "distinct", ({ key, q = {} }) => c.distinct(key, q));

const done = (f) => {
  try {
    f();
    return true;
  } catch (error) {
    return error.code;
  }
};
ask("what an index refuses", "indexes", ({ indexes, docs = [] }) => {
  const c = new Collection("i");
  return { indexes: indexes.map(({ key, ...options }) => done(() => c.createIndex(key, options))), docs: docs.map((d, _id) => done(() => c.insert({ _id, ...d }))) };
});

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
  ask("expressions", "expr", (e) => project(documents.one[0], { _id: 0, v: e, t: { $type: e } }, { useBigInt64: true }));
  ask("pipelines", "aggregate", (stages) => db.collection("docs").aggregate(stages).fetch());
  ask("pipelines, plain objects", "aggregate", (stages) => aggregate(documents.docs, stages, { collections: documents, useBigInt64: true }));

  const target = db.collection("target");
  target.createIndex({ k: 1 }, { unique: true, sparse: true });
  ask("$out and $merge", "output", (stages) => {
    target.deleteMany({});
    target.insertMany(documents.target);
    db.collection("docs").aggregate(stages).fetch();
    return target.find({}, { sort: { _id: 1 } }).fetch();
  });
}

if (wrong.length) {
  console.error(`${wrong.length} of ${asked} answers differ from MongoDB's\n  ${wrong.join("\n  ")}`);
  process.exitCode = 1;
}
