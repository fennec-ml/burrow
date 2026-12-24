import { engine } from "./values.js";

/** What a query or a pipeline finds. It runs each time that this is read. */
export class Results {
  #find;
  constructor(find) { this.#find = find; }

  fetch() { return this.#find(); }
  toArray() { return this.fetch(); }
  [Symbol.iterator]() { return this.fetch()[Symbol.iterator](); }

  forEach(f, self) {
    let i = 0;
    for (const doc of this) f.call(self, doc, i++, this);
  }

  map(f, self) {
    const all = [];
    this.forEach((doc, i) => all.push(f.call(self, doc, i, this)));
    return all;
  }
}

// Of each kind the first of these methods that the object has, or none. They are still methods of that object.
const methods = (object, ...kinds) => {
  const names = kinds.flat();
  if (!names.some((name) => name in Object(object))) throw new TypeError(`this needs an object with some of these functions: ${names.join(", ")}`);
  return kinds.map((kind) => object[kind.find((name) => object[name])]?.bind(object));
};

export class Cursor extends Results {
  #data;
  #settings;
  #selector;
  #options;
  #query;

  constructor(data, settings, selector, options) {
    super();
    this.#data = data;
    this.#settings = settings;
    this.#selector = selector;
    this.#with(options);
  }

  #value(v) { return engine.value(v, this.#settings.useBigInt64); }
  #idOrNull(id) { return id === null ? null : this.#value(id); }

  // ---- what to read

  #with(options) {
    this.#options = { ...this.#options, ...options };
    this.#query = engine.cursor(this.#data, this.#selector, this.#options);
    return this;
  }

  sort(sort, direction) { return this.#with({ sort: direction === undefined ? sort : [[sort, direction]] }); }
  skip(skip) { return this.#with({ skip }); }
  limit(limit) { return this.#with({ limit }); }
  project(projection) { return this.#with({ projection }); }

  // ---- reading

  fetch() {
    this.#depend();
    return engine.fetch(this.#query, this.#settings.useBigInt64);
  }

  count() {
    this.#depend();
    return engine.count(this.#query);
  }

  explain() { return engine.explain(this.#query); }

  *[Symbol.iterator]() {
    this.#depend();
    for (const doc of engine.found(this.#query)) yield this.#value(doc);
  }

  // What is read in a computation of Meteor's Tracker runs that again when it changes.
  #depend() {
    const { tracker } = this.#settings;
    if (!tracker?.active || this.#options?.reactive === false) return;
    const dependency = new tracker.Dependency();
    let begun = false;
    dependency.depend();
    tracker.onInvalidate(this.#follow({ settled() { if (begun) dependency.changed(); begun = true; } }));
  }

  // ---- following

  // First all documents are added, and after each write what it changed: then the list is settled. The engine tells of documents
  // as it has them inside, and only what is asked for becomes JavaScript's.
  #follow(listener) {
    const list = engine.follow(this.#data, this.#query, { added() {}, changed() {}, moved() {}, removed() {}, settled() {}, ...listener });
    return () => engine.stop(this.#data, list);
  }

  observe(callbacks) {
    const [added, changed, removed, moved] = methods(callbacks, ["addedAt", "added"], ["changedAt", "changed"], ["removedAt", "removed"], ["movedTo"]);
    const value = (doc) => this.#value(doc);
    const stop = this.#follow({
      added: (doc, id, i, before) => added?.(value(doc), i, this.#idOrNull(before)),
      changed: (doc, id, was, i) => changed?.(value(doc), value(was), i),
      moved: (doc, id, from, to, before) => moved?.(value(doc), from, to, this.#idOrNull(before)),
      removed: (doc, id, i) => removed?.(value(doc), i),
    });
    return { stop };
  }

  observeChanges(callbacks) {
    const [added, changed, removed, moved] = methods(callbacks, ["addedBefore", "added"], ["changed"], ["removed"], ["movedBefore"]);
    const fields = ({ _id, ...others }) => others;
    const stop = this.#follow({
      added: (doc, id, i, before) => added?.(this.#value(id), fields(this.#value(doc)), this.#idOrNull(before)),
      changed: (doc, id, was) => changed?.(this.#value(id), engine.difference(doc, was, this.#settings.useBigInt64)),
      moved: (doc, id, from, to, before) => moved?.(this.#value(id), this.#idOrNull(before)),
      removed: (doc, id) => removed?.(this.#value(id)),
    });
    return { stop };
  }

  subscribe(listener) {
    const docs = [];
    return this.#follow({
      added: (doc, id, i) => docs.splice(i, 0, this.#value(doc)),
      changed: (doc, id, was, i) => (docs[i] = this.#value(doc)),
      moved: (doc, id, from, to) => docs.splice(to, 0, ...docs.splice(from, 1)),
      removed: (doc, id, i) => docs.splice(i, 1),
      settled: () => listener([...docs]),
    });
  }
}
