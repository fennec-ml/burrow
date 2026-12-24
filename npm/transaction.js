import { engine } from "./values.js";

const refuse = (why) => { throw new TypeError(`a transaction is over when its function returns, ${why}. Await what it needs before it begins`); };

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
      // what an async function does after its first await cannot be taken back, so it does not begin
      if (work[Symbol.toStringTag] === "AsyncFunction") refuse("so it cannot be async");
      result = work();
      if (typeof result?.then === "function") refuse("and this one returned a promise. Nothing of it has happened, but what it does from now on is in no transaction");
    } catch (error) {
      this.rollBack();
      throw error;
    }
    this.commit();
    return result;
  }
}
