// MongoDB's language for objects of your own, without a collection.

import { engine } from "./values.js";

export const matcher = (selector) => engine.matcher(selector);
export const matches = (selector, doc) => engine.matcher(selector)(doc);
export const applyUpdate = (doc, change, options) => engine.updater(change, options)(doc);
export const project = (doc, projection, options) => engine.projector(projection, options)(doc);
export const sort = (docs, order) => engine.sort([...docs], order);
export const compare = (a, b) => engine.compare(a, b);

export const find = (docs, selector, { sort: order, skip = 0, limit = 0, projection, useBigInt64, ...options } = {}) => {
  engine.only([], options);
  const end = limit ? skip + limit : undefined;
  const isFound = engine.matcher(selector), shown = projection && engine.projector(projection, { selector, useBigInt64 });
  let found = [...docs].filter(isFound);
  if (order) found = engine.sort(found, order, end);
  if (skip || limit) found = found.slice(skip, end);
  return shown ? found.map(shown) : found;
};

export const aggregate = (docs, stages, { collections, useBigInt64, ...options } = {}) => {
  engine.only([], options);
  return engine.aggregateDocuments([...docs], stages, collections, useBigInt64);
};
