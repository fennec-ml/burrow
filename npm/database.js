import { Collection } from "./collection.js";
import { Transaction } from "./transaction.js";
import { engine } from "./values.js";

/** Collections that know each other by name: for $lookup and its like, for $out and $merge, and for transactions. */
export class Database {
  #settings;
  #all = new Map();
  #running = [];

  constructor(settings) { this.#settings = settings; }

  // A pipeline can name a collection that nobody has asked for yet.
  #data(name) {
    let data = this.#all.get(name);
    if (!data) {
      data = engine.collection();
      for (const transaction of this.#running) transaction.join(data);
      this.#all.set(name, data);
    }
    return data;
  }

  collection(name, options) {
    return new Collection(name, { ...this.#settings, ...options }, {
      data: this.#data(name),
      named: (other) => this.#data(other),
      transaction: (work) => this.transaction(work),
    });
  }

  transaction(work) {
    const transaction = new Transaction([...this.#all.values()]);
    this.#running.push(transaction);
    try {
      return transaction.run(work);
    } finally {
      this.#running.pop();
    }
  }
}
