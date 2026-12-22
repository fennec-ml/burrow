// Asks a real mongod every question in cases.json. Run by record.sh.
const fs = require("fs");
const cases = EJSON.parse(fs.readFileSync("cases.json", "utf8"), { relaxed: false });
const plain = JSON.parse(fs.readFileSync("cases.json", "utf8"));
const t = db.getSiblingDB("conformance");
t.dropDatabase();
const ask = (f) => {
  // bound first: mongosh awaits it here, inside the try
  try { const answer = f(); return answer; } catch (e) {
    if (e.code === undefined && !(e.writeErrors)) throw e;
    return { error: e.code };
  }
};
const fill = (name, docs) => { t[name].drop(); if (docs.length) t.runCommand({ insert: name, documents: docs }).ok || quit(1); };
const run = (cmd) => { const r = t.runCommand(cmd); if (r.writeErrors) { const e = new Error(); e.code = r.writeErrors[0].code; throw e; } return r; };
const ids = (docs) => docs.map((d) => d._id);

fill("values", cases.values.map((v, i) => ({ _id: i, a: v })).concat([{ _id: cases.values.length }]));
const matrix = {};
for (const op of cases.operators.map(String))
  matrix[op] = cases.values.map((v) => ask(() => {
    const cond = op === "literal" ? v : op === "$in" || op === "$nin" ? { [op]: [v] }
      : op.startsWith("$not$") ? { $not: { [op.slice(4)]: v } } : { [op]: v };
    return ids(run({ find: "values", filter: { a: cond }, sort: { _id: 1 }, batchSize: 1000 }).cursor.firstBatch);
  }));
const order = ids(run({ find: "values", sort: { a: 1, _id: 1 }, batchSize: 1000 }).cursor.firstBatch);
const orderDown = ids(run({ find: "values", sort: { a: -1, _id: 1 }, batchSize: 1000 }).cursor.firstBatch);

fill("docs", cases.docs);
fill("others", cases.others);
const find = cases.find.map((c) => ask(() => {
  const r = run({ find: "docs", filter: c.q || {}, projection: c.fields || {}, sort: c.sort || { _id: 1 }, skip: c.skip || 0, limit: c.limit || 0 }).cursor.firstBatch;
  return c.fields ? r : ids(r);
}));
fill("places", cases.places);
t.places.createIndex({ at: "2dsphere" });
t.places.createIndex({ p: "2d" });
const geo = cases.geo.map((q) => ask(() => {
  const near = /\$near/.test(JSON.stringify(q));
  return ids(run(Object.assign({ find: "places", filter: q }, near ? {} : { sort: { _id: 1 } })).cursor.firstBatch);
}));
const update = cases.update.map((c) => ask(() => {
  fill("u", c.d ? [Object.assign({ _id: 1 }, c.d)] : []);
  const u = { q: c.q || {}, u: c.u, upsert: !!c.upsert };
  if (c.filters) u.arrayFilters = c.filters;
  run({ update: "u", updates: [u] });
  return run({ find: "u" }).cursor.firstBatch;
}));
const aggregate = cases.aggregate.map((p) => ask(() => run({ aggregate: "docs", pipeline: p, cursor: {} }).cursor.firstBatch));
const output = cases.output.map((p) => ask(() => {
  fill("target", cases.target);
  t.target.createIndex({ k: 1 }, { unique: true, sparse: true });
  run({ aggregate: "docs", pipeline: p, cursor: {} });
  return run({ find: "target", sort: { _id: 1 } }).cursor.firstBatch;
}));
fill("e", [cases.exprDoc]);
const expr = cases.expr.map((e) => ask(() => run({ aggregate: "e", pipeline: [{ $project: { _id: 0, v: e, t: { $type: e } } }], cursor: {} }).cursor.firstBatch[0]));

const line = (x) => EJSON.stringify(x, { relaxed: false });
const lines = (xs) => "[\n" + xs.map((x) => "  " + line(x)).join(",\n") + "\n]";
fs.writeFileSync("answers.json",
  "{\n\"version\": " + JSON.stringify(db.version()) +
  ",\n\"matrix\": {\n" + Object.entries(matrix).map(([op, rows]) => JSON.stringify(op) + ": " + lines(rows)).join(",\n") + "\n}" +
  ",\n\"order\": " + line(order) + ",\n\"orderDown\": " + line(orderDown) +
  ",\n\"find\": " + lines(find) + ",\n\"geo\": " + lines(geo) + ",\n\"update\": " + lines(update) + ",\n\"aggregate\": " + lines(aggregate) + ",\n\"output\": " + lines(output) + ",\n\"expr\": " + lines(expr) + "\n}\n");
