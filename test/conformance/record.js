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
const run = (cmd, options, on = t) => {
  const r = on.runCommand(cmd, options);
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

// ---- what change streams tell

const at = (cmd, client = db.getMongo()) => { const { $db = "events", ...rest } = cmd; return [rest, client.getDB($db)]; };
const together = (cmds) => {
  const session = db.getMongo().startSession();
  session.startTransaction();
  for (const cmd of cmds) { const [rest, on] = at(cmd, { getDB: (name) => session.getDatabase(name) }); run(rest, undefined, on); }
  session.commitTransaction();
  session.endSession();
};
const send = (cmd) => { if (cmd.transaction) return together(cmd.transaction); const [rest, on] = at(cmd); run(rest, undefined, on); };

// a time after all that was done, as it is in a token
const until = () => {
  const { t, i } = db.adminCommand({ appendOplogNote: 1, data: {} }).operationTime;
  return [t, i].map((n) => n.toString(16).toUpperCase().padStart(8, "0")).join("");
};
// all that a new stream tells of what is done now, and has been done after what it begins with
const stream = ({ on, $db, stages = [] }, spec, work = () => {}) => {
  const open = { aggregate: on, pipeline: [{ $changeStream: spec }, ...stages], cursor: {}, $db };
  const [rest, where] = at(open);
  let { cursor } = run(rest, typed, where);
  work();
  const answer = { events: [...cursor.firstBatch] }, end = until(), collection = on == 1 ? "$cmd.aggregate" : on;
  try {
    while (cursor.id != 0 && cursor.postBatchResumeToken._data.slice(2, 18) < end) {
      cursor = run({ getMore: cursor.id, collection, maxTimeMS: 100 }, typed, where).cursor;
      answer.events.push(...cursor.nextBatch);
    }
  } catch (e) { answer.error = e.code; }
  if (cursor.id == 0) answer.end = true; else where.runCommand({ killCursors: collection, cursors: [cursor.id] });
  return answer;
};
// without what is another one each time
const plainly = () => {
  const seen = [];
  const number = (uuid) => { if (!seen.includes(uuid)) seen.push(uuid); return "uuid " + (seen.indexOf(uuid) + 1); };
  const plain = (key, v) => {
    if (key === "_id" && v?._data) return "token";
    if (["clusterTime", "wallTime", "lsid", "txnNumber"].includes(key)) return key;
    if (key === "coll") return v.replace(/^tmp\.agg_out\..*/, "tmp.agg_out").replace(/^tmp.{5}\./, "tmp.");
    if (v?._bsontype === "Binary" && v.sub_type === 4) return number(v.toString("hex"));
    if (Array.isArray(v)) return v.map((e) => plain("", e));
    return Object.prototype.toString.call(v) === "[object Object]" && !v._bsontype ? Object.fromEntries(Object.entries(v).map(([k, e]) => [k, plain(k, e)])) : v;
  };
  return (answer) => ({ ...answer, events: answer.events.filter((e) => e.ns?.db !== "config").map((e) => plain("", e)) });
};
const events = (c) => {
  for (const name of ["events", "events2"]) db.getSiblingDB(name).dropDatabase();
  (c.before || []).forEach(send);
  const refused = [], plain = plainly();
  const work = () => (c.do || []).forEach((cmd) => { const code = said(() => send(cmd)); if (code !== true) refused.push(code); });
  const { events, ...rest } = stream(c, c.stream || {}, work);
  const from = { resumeAfter: "_id", startAfter: "_id", startAtOperationTime: "clusterTime" };
  const known = (spec) => Object.fromEntries(Object.entries(spec).map(([k, v]) => [k, from[k] ? events[v][from[k]] : v]));
  const again = ({ on = c.on, ...spec }) => { try { return plain(stream({ ...c, on }, known(spec))); } catch (e) { if (e.code === undefined) throw e; return { error: e.code }; } };
  return { ...plain({ events, ...rest }), ...(refused.length ? { refused } : {}), ...(c.again ? { again: c.again.map(again) } : {}) };
};

// ---- whole commands, one after the other in a database of their own, or in the one that they name

// what is another thing each time or for each machine, what only a member of a replica set says, and the words of a refusal
const differs = [
  "ok", "id", "ns", "nss", "uuid", "errmsg", "$clusterTime", "operationTime", "opTime", "electionId", "commitQuorum", "command", "serverInfo", "serverParameters",
  "explainVersion", "isCached", "memLimit", "optimizationTimeMillis", "queryHash", "queryShapeHash", "planCacheShapeHash", "planCacheKey",
];
const kept = (v) => {
  if (Array.isArray(v)) return v.map(kept);
  if (Object.prototype.toString.call(v) !== "[object Object]" || v._bsontype) return v;
  return Object.fromEntries(Object.entries(v).filter(([name]) => !differs.includes(name)).map(([name, v]) => [name, kept(v)]));
};
const commands = (name) => {
  db.getSiblingDB(name).dropDatabase();
  return ({ $db = name, ...cmd }) => kept(db.getSiblingDB($db).runCommand(cmd, typed));
};

// with the words of a refusal
const told = (f) => (c) => {
  let answer;
  try { answer = f(c); } catch (e) {
    if (e.code === undefined) throw e;
    answer = { error: e.code, says: e.message };
  }
  return answer;
};

// {in: "a1", …} is a statement in the first transaction of the client a, and begins it if it is the first of that name
const statements = (name) => {
  const alone = commands(name), sessions = {}, last = {};
  return ({ in: it, $db = name, ...cmd }) => {
    if (!it) return alone({ $db, ...cmd });
    const who = it[0], verb = ["commitTransaction", "abortTransaction"].find((v) => cmd[v]);
    if (!sessions[who]) sessions[who] = db.getMongo().startSession();
    const session = sessions[who];
    if (last[who] !== it) session.startTransaction();
    last[who] = it;
    try {
      if (verb === "commitTransaction") { session.commitTransaction(); return {}; }
      if (verb === "abortTransaction") { session.abortTransaction(); return {}; }
      return kept(session.getDatabase($db).runCommand(cmd, typed));
    } catch (e) {
      if (e.code === undefined || !e.errorLabels?.length) throw e;
      return { error: e.code, errorLabels: e.errorLabels };
    }
  };
};

// what a collection lists once it has these indexes, or what is said of the one that is refused: without what is another thing each time
const kinds = {
  series: { timeseries: { timeField: "t", metaField: "m" } },
  clustered: { clusteredIndex: { key: { _id: 1 }, unique: true, name: "own" } },
  french: { collation: { locale: "fr" } },
};
const specifications = ({ on = "plain", docs = [], there, ask }) => {
  t[on].drop();
  if (on !== "none") t.createCollection(on, kinds[on]);
  add(on, docs);
  if (there) run({ createIndexes: on, indexes: there });
  try { run({ createIndexes: on, indexes: ask }); } catch (e) {
    if (e.code === undefined) throw e;
    const says = e.message.replace(/[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}/g, "<uuid>").replace(/collection scan stopped\..*?:: caused by :: /, "");
    return { error: e.code, says };
  }
  return batch({ listIndexes: on }, typed);
};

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
  events,
  aggregate: (p) => batch({ aggregate: "docs", pipeline: p, cursor: {} }),
  stages: (c) => batch({ aggregate: c.from, pipeline: c.ask, cursor: {} }, typed),
  joins: (c) => batch({ aggregate: c.from, pipeline: c.ask, cursor: {} }, typed),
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
  // in their order, and those that are the same together
  languages: ({ collation, texts }) => {
    refill("texts", texts.map((text, _id) => ({ _id, text })));
    const pipeline = [
      { $setWindowFields: { sortBy: { text: 1 }, output: { place: { $denseRank: {} } } } }, { $sort: { _id: 1 } },
      { $group: { _id: "$place", same: { $push: "$text" } } }, { $sort: { _id: 1 } },
    ];
    return batch({ aggregate: "texts", pipeline, cursor: { batchSize: 1000 }, collation }).map((d) => d.same);
  },
  specifications,
  texts: commands("texts"),
  fusion: told(commands("fusion")),
  records: told(commands("records")),
  javascript: told(commands("javascript")),
  collations: commands("collations"),
  buckets: commands("buckets"),
  transactions: statements("transactions"),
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
    const text = EJSON.stringify(answer, { relaxed: false });
    if (text.length > 100000) throw new Error(`${text.length} characters are too many for this folder, ask only how large it is: ${line.slice(0, 300)}`);
    return line + "\n=> " + text;
  };
  const lines = fs.readFileSync(topic + ".txt", "utf8").split("\n").filter((l) => !l.startsWith("=> "));
  fs.writeFileSync(topic + ".txt", lines.map(answered).join("\n"));
}
