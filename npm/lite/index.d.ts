// The lite edition: everything but expressions, pipelines, indexes, schemas and places, in two fifths of the size.

import type { Collection as Whole, CollectionOptions, Database as WholeDatabase, Document } from "../index.js";

export {
  applyUpdate, Binary, BSONRegExp, Code, compare, Decimal128, Double, EJSON, find, matcher, matches, MaxKey, MinKey, MongoError, ObjectId, project,
  setClasses, sort, Timestamp,
} from "../index.js";

export type {
  CollectionOptions, Condition, Cursor, DeleteResult, Direction, Document, Filter, FindOneAndUpdateOptions, FindOptions, Insert,
  InsertManyResult, InsertOneResult, ObserveCallbacks, ObserveChangesCallbacks, Operators, Projected, Projection, Selector, Sort, Tracker, TypeName,
  Update, UpdateFilter, UpdateOptions, UpdateResult, WithId,
} from "../index.js";

export type Collection<T extends Document = Document> = Omit<Whole<T>, "aggregate" | "createIndex" | "createIndexes" | "dropIndex" | "indexes">;
export const Collection: new <T extends Document = Document>(name?: string | null, options?: CollectionOptions) => Collection<T>;

export type Database = Omit<WholeDatabase, "collection"> & {
  collection<T extends Document = Document>(name: string, options?: CollectionOptions): Collection<T>;
};
export const Database: new (options?: CollectionOptions) => Database;
