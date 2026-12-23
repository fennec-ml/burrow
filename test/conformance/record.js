// Asks a real mongod every question and writes its answer below it. Run by record.sh.
const fs = require("fs");
const t = db.getSiblingDB("conformance");
t.dropDatabase();
const fill = (name, docs) => { t[name].drop(); t.createCollection(name); if (docs.length) t.runCommand({ insert: name, documents: docs }).ok || quit(1); };
const run = (cmd) => {
  const r = t.runCommand(cmd);
  if (r.writeErrors) throw Object.assign(new Error(r.writeErrors[0].errmsg), { code: r.writeErrors[0].code });
  return r;
};
const batch = (cmd) => run(cmd).cursor.firstBatch;
const ids = (docs) => docs.map((d) => d._id);
const some = (q, names) => Object.fromEntries(names.filter((k) => q[k] !== undefined).map((k) => [k, q[k]]));

const said = (f) => { try { f(); return true; } catch (e) { if (e.code === undefined) throw e; return e.code; } };

const find = (name) => (c) => {
  const near = /"\$near/.test(JSON.stringify(c.q));
  const docs = batch({ find: name, filter: c.q || {}, ...(near ? {} : { sort: { _id: 1 } }), ...some(c, ["sort", "skip", "limit"]), projection: c.fields || {}, batchSize: 1000 });
  return c.fields ? docs : ids(docs);
};
const topics = {
  values: find("values"),
  find: find("docs"),
  projection: find("docs"),
  sort: find("lists"),
  distinct: (c) => run({ distinct: "docs", key: c.key, query: c.q || {} }).values,
  indexes: (c) => {
    fill("i", []);
    const named = (d) => ({ name: Object.entries(d.key).map(([k, v]) => `${k}_${v}`).join("_"), ...d });
    return {
      indexes: c.indexes.map((d) => said(() => run({ createIndexes: "i", indexes: [named(d)] }))),
      docs: (c.docs || []).map((d, i) => said(() => run({ insert: "i", documents: [{ _id: i, ...d }] }))),
    };
  },
  geo: find("places"),
  update: (c) => {
    fill("u", c.d ? [Object.assign({ _id: 1 }, c.d)] : []);
    const r = run({ update: "u", updates: [{ q: c.q || {}, u: c.u, upsert: !!c.upsert, ...(c.filters ? { arrayFilters: c.filters } : {}) }] });
    return { docs: batch({ find: "u" }), n: r.n, nModified: r.nModified };
  },
  aggregate: (p) => batch({ aggregate: "docs", pipeline: p, cursor: {} }),
  output: (p) => {
    fill("target", documents.target);
    t.target.createIndex({ k: 1 }, { unique: true, sparse: true });
    run({ aggregate: "docs", pipeline: p, cursor: {} });
    return batch({ find: "target", sort: { _id: 1 } });
  },
  expr: (e) => batch({ aggregate: "one", pipeline: [{ $project: { _id: 0, v: e, t: { $type: e } } }], cursor: {} })[0],
};

const documents = EJSON.parse(fs.readFileSync("documents.json", "utf8"), { relaxed: false });
for (const [name, docs] of Object.entries(documents)) fill(name, docs);
t.places.createIndex({ at: "2dsphere" });
t.places.createIndex({ p: "2d" });

const wanted = (process.env.TOPICS || "").split(" ").filter(Boolean);
for (const topic of wanted.length ? wanted : Object.keys(topics)) {
  const answered = (line) => {
    if (line === "" || line.startsWith("#")) return line;
    let answer;
    // bound first: mongosh awaits it here, inside the try
    try { answer = topics[topic](EJSON.parse(line, { relaxed: false })); } catch (e) {
      if (e.code === undefined) throw e;
      answer = { error: e.code };
    }
    return line + "\n=> " + EJSON.stringify(answer, { relaxed: false });
  };
  const lines = fs.readFileSync(topic + ".txt", "utf8").split("\n").filter((l) => !l.startsWith("=> "));
  fs.writeFileSync(topic + ".txt", lines.map(answered).join("\n"));
}
