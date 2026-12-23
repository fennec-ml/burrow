import { engine } from "./values.js";

/** The writes to some collections, of which the live queries hear when it is over. */
export class Transaction {
  #open;
  constructor(collections) { this.#open = collections.map((data) => [data, engine.start(data)]); }
  join(data) { this.#open.push([data, engine.start(data)]); }
  commit() { for (const [data, start] of this.#open) engine.commit(data, start); }
  rollBack() { for (const [data, start] of this.#open) engine.rollBack(data, start); }

  run(work) {
    let result;
    try {
      result = work();
      if (typeof result?.then === "function") throw new TypeError("a transaction ends when its function returns, which an async one does too early");
    } catch (error) {
      this.rollBack();
      throw error;
    }
    this.commit();
    return result;
  }
}
