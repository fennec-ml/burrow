// A test, and nothing to read unless it fails.

export { deepStrictEqual as same, equal, fail, match, ok } from "node:assert/strict";
import { equal, fail } from "node:assert/strict";

// Debian 12 has a Node that is older than those that the package is for.
if (parseInt(process.versions.node) < 20) {
  console.log(`skipped: needs Node 20, and this is ${process.versions.node}`);
  process.exit();
}

export const test = async (name, f) => {
  try {
    await f();
  } catch (error) {
    // a command that failed has said why
    console.error(`${name}: ${error.stdout ?? ""}${error.stack}`);
    process.exitCode = 1;
  }
};

export const thrown = (f) => {
  try {
    f();
  } catch (error) {
    return error;
  }
  fail("nothing was thrown");
};

/** That it is refused with this number of MongoDB's. */
export const refused = (code, f) => {
  const error = thrown(f);
  if (error.name !== "MongoError") throw error;
  equal(error.code, code, error.message);
};
