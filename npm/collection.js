import { Cursor, Results } from "./cursor.js";
import { Transaction } from "./transaction.js";
import { engine, MongoError } from "./values.js";

// find() finds everything, and find(undefined) nothing: that is a mistake, and must not find somebody else's document.
const asked = (args) => (args.length ? args : [{}]);

const hasOperators = (change) => Array.isArray(change) || Object.keys(change ?? {})[0]?.startsWith("$");

const refuse = (why, code = 9) => { throw new MongoError(why, code); };
const withOperators = (change) => (hasOperators(change) ? change : refuse("an update has operators such as $set: replaceOne is for a whole document"));
const whole = (doc) => (hasOperators(doc) ? refuse("this is for a whole document: updateOne is for operators such as $set") : doc);

const outcome = ({ matched, modified, upserted }) => ({
  acknowledged: true,
  modifiedCount: modified,
  upsertedId: upserted ?? null,
  upsertedCount: upserted === undefined ? 0 : 1,
  matchedCount: matched,
});

// What a collection has that is in no Database.
const alone = (name) => {
  const data = engine.collection();
  return {
    data,
    named(other) {
      return other === name ? data : refuse(`there is no collection '${other}' here: those of one Database know each other`, 26);
    },
    transaction: (work) => new Transaction([data]).run(work),
  };
};

export class Collection {
  #data;
  #database;
  #generateId;
  #settings;

  constructor(name = null, { generateId = engine.randomId, validator, ...settings } = {}, database = alone(name)) {
    engine.only(["tracker", "useBigInt64"], settings);
    this.name = name;
    this.#data = database.data;
    this.#database = database;
    this.#generateId = generateId;
    this.#settings = settings;
    if (validator) engine.setValidator(this.#data, validator);
  }

  // ---- reading

  find(...query) {
    const [selector, options] = asked(query);
    return new Cursor(this.#data, this.#settings, selector, options);
  }

  findOne(...query) {
    const [selector, options] = asked(query);
    return this.find(selector, { ...options, limit: 1 }).fetch()[0] ?? null;
  }

  countDocuments(...query) { return this.find(...query).count(); }
  estimatedDocumentCount() { return this.find().count(); }

  distinct(key, ...query) {
    const [selector, options] = asked(query);
    engine.only([], options);
    return engine.distinct(this.#data, key, selector, this.#settings.useBigInt64);
  }

  aggregate(stages, options) {
    engine.only([], options);
    return new Results(() => engine.aggregate(this.#data, stages, this.#database.named, this.#settings.useBigInt64));
  }

  // ---- writing, as Meteor has it

  #value(v) { return engine.value(v, this.#settings.useBigInt64); }

  #modify(selector, change, options) {
    const done = engine.modify(this.#data, selector, change, options, this.#generateId);
    return { ...done, upserted: done.upserted === undefined ? undefined : this.#value(done.upserted) };
  }

  insert(doc) { return this.#value(engine.insert(this.#data, doc, this.#generateId)); }

  update(selector, change, { multi = false, ...options } = {}) {
    if (multi) withOperators(change);
    const { matched, upserted } = this.#modify(selector, change, multi ? options : { ...options, limit: 1 });
    return upserted === undefined ? matched : 1;
  }

  upsert(selector, change, { multi = false, ...options } = {}) {
    if (multi) withOperators(change);
    const { matched, upserted } = this.#modify(selector, change, { ...options, upsert: true, limit: multi ? 0 : 1 });
    return upserted === undefined ? { numberAffected: matched } : { numberAffected: 1, insertedId: upserted };
  }

  remove(selector) { return engine.take(this.#data, selector, {}).count; }

  // ---- writing, as MongoDB's driver has it

  insertOne(doc, options) {
    engine.only([], options);
    return { acknowledged: true, insertedId: this.insert(doc) };
  }

  insertMany(docs, { ordered = true, ...options } = {}) {
    engine.only([], options);
    if (!Array.isArray(docs)) refuse("insertMany is for an array of documents, and insertOne for one", 14);
    const insertedIds = {}, writeErrors = [];
    let insertedCount = 0;
    // the live queries hear of all at once, also of those before one that is refused
    const together = new Transaction([this.#data]);
    try {
      for (const [index, doc] of docs.entries()) {
        try {
          insertedIds[index] = this.insert(doc);
          insertedCount++;
        } catch (error) {
          if (!(error instanceof MongoError)) throw error;
          writeErrors.push({ index, code: error.code, errmsg: error.message });
          if (ordered) break;
        }
      }
    } finally {
      together.commit();
    }
    if (!writeErrors.length) return { acknowledged: true, insertedCount, insertedIds };
    const [{ errmsg, code }] = writeErrors;
    throw Object.assign(new MongoError(errmsg, code), { writeErrors, insertedCount, insertedIds });
  }

  updateOne(selector, change, options) { return outcome(this.#modify(selector, withOperators(change), { ...options, limit: 1 })); }
  updateMany(selector, change, options) { return outcome(this.#modify(selector, withOperators(change), options)); }
  replaceOne(selector, doc, options) { return outcome(this.#modify(selector, whole(doc), { ...options, limit: 1 })); }

  #delete(selector, options) { return { acknowledged: true, deletedCount: engine.take(this.#data, selector, options).count }; }
  deleteOne(selector, options) { return this.#delete(selector, { ...options, limit: 1 }); }
  deleteMany(selector, options) { return this.#delete(selector, options); }

  #show(doc, selector, projection) { return doc && engine.show(doc, selector, { projection }, this.#settings.useBigInt64); }

  #findAndChange(selector, change, { returnDocument = "before", projection, ...options } = {}) {
    const { was, is } = this.#modify(selector, change, { ...options, limit: 1 });
    return this.#show(returnDocument === "after" ? is : was, selector, projection);
  }

  findOneAndUpdate(selector, change, options) { return this.#findAndChange(selector, withOperators(change), options); }
  findOneAndReplace(selector, doc, options) { return this.#findAndChange(selector, whole(doc), options); }

  findOneAndDelete(selector, { projection, ...options } = {}) {
    return this.#show(engine.take(this.#data, selector, { ...options, limit: 1 }).was, selector, projection);
  }

  transaction(work) { return this.#database.transaction(work); }

  // ---- indexes

  createIndex(keys, options) { return engine.createIndex(this.#data, keys, options); }
  createIndexes(indexes) { return indexes.map(({ key, ...options }) => this.createIndex(key, options)); }
  dropIndex(name) { engine.dropIndex(this.#data, name); }
  indexes() { return engine.indexes(this.#data); }
}
