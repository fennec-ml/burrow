import { engine } from "./values.js";

const isOptions = (value) => typeof value === "object" && value !== null && !Array.isArray(value);

/** MongoDB's extended JSON: text that loses nothing. */
export const EJSON = {
  serialize: (value, { relaxed = true, ...options } = {}) => {
    engine.only([], options);
    return engine.toEjson(value, relaxed);
  },
  deserialize: (json, { useBigInt64, ...options } = {}) => {
    engine.only([], options);
    return engine.ofEjson(json, useBigInt64);
  },
  // as JSON.stringify, with options as the last argument
  stringify: (value, replacer, space, options) => {
    if (isOptions(replacer)) return EJSON.stringify(value, null, undefined, replacer);
    if (isOptions(space)) return EJSON.stringify(value, replacer, undefined, space);
    return JSON.stringify(EJSON.serialize(value, options), replacer, space);
  },
  parse: (text, options) => EJSON.deserialize(JSON.parse(text), options),
  clone: (value) => engine.clone(value),
  equals: (a, b) => engine.compare(a, b) === 0,
};
