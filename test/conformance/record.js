// Asks a real mongod every question and writes its answer below it. Run by record.sh.
const fs = require("fs");
// only a replica set has change streams
rs.initiate({ _id: "alone", members: [{ _id: 0, host }] });
while (!db.hello().isWritablePrimary) sleep(50);
// nothing here has to outlive a power cut
db.adminCommand({ setDefaultRWConcern: 1, defaultWriteConcern: { w: 1 } });
const t = db.getSiblingDB("conformance");
t.dropDatabase();
const add = (name, docs) => { if (docs.length) t.runCommand({ insert: name, documents: docs }).ok || quit(1); };
const fill = (name, docs) => { t[name].drop(); t.createCollection(name); add(name, docs); };
// its indexes stay, and mongod is much quicker than with a new one
const refill = (name, docs) => { t.runCommand({ delete: name, deletes: [{ q: {}, limit: 0 }] }); add(name, docs); };
const run = (cmd, options) => {
  const r = t.runCommand(cmd, options);
  if (r.writeErrors) throw Object.assign(new Error(r.writeErrors[0].errmsg), { code: r.writeErrors[0].code });
  return r;
};
const batch = (cmd, options) => run(cmd, options).cursor.firstBatch;
// numbers keep their types, which are all the same number to the shell otherwise
const typed = { promoteValues: false };
const ids = (docs) => docs.map((d) => d._id);
const some = (q, names) => Object.fromEntries(names.filter((k) => q[k] !== undefined).map((k) => [k, q[k]]));

const update = (c) => run({ update: "u", updates: [{ q: c.q || {}, u: c.u, upsert: !!c.upsert, ...(c.filters ? { arrayFilters: c.filters } : {}) }] });
const said = (f) => { try { f(); return true; } catch (e) { if (e.code === undefined) throw e; return e.code; } };

const find = (name) => (c) => {
  const near = /"\$near/.test(JSON.stringify(c.q));
  const docs = batch({ find: name, filter: c.q || {}, ...(near ? {} : { sort: { _id: 1 } }), ...some(c, ["sort", "skip", "limit"]), projection: c.fields || {}, batchSize: 1000 });
  return c.fields ? docs : ids(docs);
};
const computed = (e, options) => batch({ aggregate: "one", pipeline: [{ $project: { _id: 0, v: e, t: { $type: e } } }], cursor: {} }, options)[0];
const distinct = (name) => (c) => run({ distinct: name, key: c.key, query: c.q || {} }).values;
const topics = {
  values: find("values"),
  find: find("docs"),
  projection: find("docs"),
  sort: find("lists"),
  distinct: distinct("docs"),
  indexes: (c) => {
    fill("i", []);
    const named = (d) => ({ name: Object.entries(d.key).map(([k, v]) => `${k}_${v}`).join("_"), ...d });
    return {
      indexes: c.indexes.map((d) => said(() => run({ createIndexes: "i", indexes: [named(d)] }))),
      docs: (c.docs || []).map((d, i) => said(() => run({ insert: "i", documents: [{ _id: i, ...d }] }))),
    };
  },
  geo: find("places"),
  matching: (c) => { refill("m", c.docs.map((d, i) => ({ _id: i, ...d }))); return (c.key ? distinct : find)("m")(c); },
  update: (c) => {
    refill("u", c.d ? [Object.assign({ _id: 1 }, c.d)] : []);
    const r = update(c);
    return { docs: batch({ find: "u" }, typed), n: r.n, nModified: r.nModified };
  },
  changes: (c) => {
    refill("u", [Object.assign({ _id: 1 }, c.d)]);
    const stream = t.u.watch([], { showExpandedEvents: true, maxAwaitTimeMS: 20, ...typed });
    if (update(c).nModified === 0) return null;
    for (;;) {
      const e = stream.tryNext();
      if (e) { stream.close(); return e.operationType === "update" ? e.updateDescription : e.operationType; }
    }
  },
  aggregate: (p) => batch({ aggregate: "docs", pipeline: p, cursor: {} }),
  stages: (c) => batch({ aggregate: c.from, pipeline: c.ask, cursor: {} }, typed),
  nearby: (p) => batch({ aggregate: "places", pipeline: p, cursor: {} }),
  output: (p) => {
    refill("target", documents.target);
    run({ aggregate: "docs", pipeline: p, cursor: {} });
    return batch({ find: "target", sort: { _id: 1 } }, typed);
  },
  expr: computed,
  strings: computed,
  dates: computed,
  numbers: (e) => computed(e, typed),
  arrays: (e) => computed(e, typed),
};

const documents = EJSON.parse(fs.readFileSync("documents.json", "utf8"), { relaxed: false });
for (const [name, docs] of Object.entries(documents)) fill(name, docs);
t.places.createIndex({ at: "2dsphere" });
t.places.createIndex({ p: "2d" });
t.target.createIndex({ k: 1 }, { unique: true, sparse: true });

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
