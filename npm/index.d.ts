// The types of @fennec-ml/burrow. They need TypeScript 5.0 or later.

/** Any document. */
export type Document = { [field: string]: any };

// ---- Documents --------------------------------------------------------------------------------

type IdOf<T> = "_id" extends keyof T ? NonNullable<T["_id"]> : string;
type WithoutId<T> = T extends unknown ? { [K in keyof T as K extends "_id" ? never : K]: T[K] } : never;

/** A document as it comes out of a collection, always with an `_id`: a string, unless the type of the documents says otherwise. */
export type WithId<T> = T extends { _id: {} } ? T : WithoutId<T> & { _id: IdOf<T> };

/** A document as it goes into a collection, which makes an `_id` where there is none. */
export type Insert<T> = WithoutId<T> & (IdOf<T> extends string | object ? { _id?: IdOf<T> } : { _id: IdOf<T> });

type Names<T> = T extends unknown ? keyof T & string : never;
/** Fields inside of others: `"address.city"`, `"tags.0"`, `"items.$[x].done"`. Only the first name is checked. */
type Paths<T, V = any> = { [path in `${Names<T>}.${string}`]: V };

type Num = number | bigint | Double | Decimal128;
type Element<V> = V extends readonly (infer E)[] ? E : never;
type FieldsOf<T, V> = { [K in keyof T as NonNullable<T[K]> extends V ? K : never]: NonNullable<T[K]> };
type Arrays<T> = FieldsOf<T, readonly any[]>;

// ---- Selectors ----------------------------------------------------------------------------------

/** The names that `$type` knows, and their numbers. */
export type TypeName =
  | "double" | "string" | "object" | "array" | "binData" | "objectId" | "bool" | "date" | "null" | "regex" | "javascript"
  | "int" | "timestamp" | "long" | "decimal" | "minKey" | "maxKey" | "number" | number;

/** What a field can be compared with: a value of its type, and for an array also that of an element. */
type Operand<V> = V extends readonly (infer E)[] ? V | Operand<E> : V extends number | bigint ? Num : V;

type Pattern<V> = V extends string ? RegExp | BSONRegExp : V extends readonly (infer E)[] ? Pattern<E> : never;

export interface Operators<V> {
  $eq?: Operand<V> | null;
  $ne?: Operand<V> | null;
  $gt?: Operand<V>;
  $gte?: Operand<V>;
  $lt?: Operand<V>;
  $lte?: Operand<V>;
  $in?: readonly (Operand<V> | Pattern<V> | null)[];
  $nin?: readonly (Operand<V> | Pattern<V> | null)[];
  $not?: Operators<V> | Pattern<V>;
  $exists?: boolean;
  $type?: TypeName | readonly TypeName[];
  $regex?: string | RegExp;
  $options?: string;
  $mod?: readonly [divisor: number, remainder: number];
  $all?: readonly (Operand<V> | Pattern<V> | { $elemMatch: ElementFilter<Element<V>> })[];
  $size?: number;
  $elemMatch?: ElementFilter<Element<V>>;
  $bitsAllSet?: number | readonly number[] | Uint8Array;
  $bitsAnySet?: number | readonly number[] | Uint8Array;
  $bitsAllClear?: number | readonly number[] | Uint8Array;
  $bitsAnyClear?: number | readonly number[] | Uint8Array;
  $geoWithin?: Document;
  $geoIntersects?: Document;
  $near?: Document | readonly [longitude: number, latitude: number];
  $nearSphere?: Document | readonly [longitude: number, latitude: number];
  $minDistance?: number;
  $maxDistance?: number;
}

type ElementFilter<E> = [E] extends [never] ? never : E extends object ? Filter<E> | Operators<E> : Operators<E>;

export type Condition<V> = Operand<V> | Pattern<V> | Operators<V> | (undefined extends V ? null : never);

/** Which documents: `{ age: { $gte: 18 }, "address.city": "Bonn" }`. The fields are checked, and what is inside of them is not. */
export type Filter<T> = { [K in keyof T]?: Condition<T[K]> } & { _id?: Condition<IdOf<T>> } & Paths<T> & {
    $and?: readonly Filter<T>[];
    $or?: readonly Filter<T>[];
    $nor?: readonly Filter<T>[];
    /** An expression over the document. Not in the lite edition. */
    $expr?: any;
    /** Not in the lite edition. */
    $jsonSchema?: Document;
    $comment?: string;
  };

/** A filter, or an `_id` by itself. `undefined` and `null` find nothing: they are mistakes, and must not find everything. */
export type Selector<T> = Filter<T> | IdOf<T> | null | undefined;

// ---- Updates ----------------------------------------------------------------------------------------

type Values<T> = { readonly [K in keyof T]?: T[K] } & Paths<T>;
type Numbers<T> = { readonly [K in keyof FieldsOf<T, Num>]?: Num } & Paths<T, Num>;

export interface UpdateFilter<T> {
  $set?: Values<T>;
  /** Only when an upsert inserts. */
  $setOnInsert?: Values<T>;
  $unset?: { readonly [K in keyof T]?: "" | true | 1 } & Paths<T, "" | true | 1>;
  $inc?: Numbers<T>;
  $mul?: Numbers<T>;
  $min?: Values<T>;
  $max?: Values<T>;
  $rename?: { readonly [K in keyof T]?: string } & Paths<T, string>;
  $currentDate?: { readonly [K in keyof T]?: true | { $type: "date" | "timestamp" } } & Paths<T, true | { $type: "date" | "timestamp" }>;
  $bit?: { readonly [K in keyof FieldsOf<T, Num>]?: { and?: number | bigint; or?: number | bigint; xor?: number | bigint } } & Paths<T>;
  $push?: {
    readonly [K in keyof Arrays<T>]?:
      | Element<Arrays<T>[K]>
      | { $each: readonly Element<Arrays<T>[K]>[]; $slice?: number; $position?: number; $sort?: 1 | -1 | { [field: string]: 1 | -1 } };
  } & Paths<T>;
  $addToSet?: { readonly [K in keyof Arrays<T>]?: Element<Arrays<T>[K]> | { $each: readonly Element<Arrays<T>[K]>[] } } & Paths<T>;
  $pop?: { readonly [K in keyof Arrays<T>]?: 1 | -1 } & Paths<T, 1 | -1>;
  $pull?: { readonly [K in keyof Arrays<T>]?: ElementFilter<Element<Arrays<T>[K]>> | Element<Arrays<T>[K]> } & Paths<T>;
  $pullAll?: { readonly [K in keyof Arrays<T>]?: readonly Element<Arrays<T>[K]>[] } & Paths<T, readonly any[]>;
}

/** Operators such as `$set`, or a pipeline, which the lite edition does not have. */
export type Update<T> = UpdateFilter<T> | readonly Pick<Stage, "$set" | "$addFields" | "$unset" | "$project" | "$replaceRoot" | "$replaceWith">[];

// ---- Pipelines ----------------------------------------------------------------------------------------

/** One step of a pipeline. The names are checked, and what is an expression or a selector is not. */
export interface Stage {
  $match?: Document;
  $project?: Document;
  $set?: Document;
  $addFields?: Document;
  $unset?: string | readonly string[];
  $replaceRoot?: { newRoot: any };
  $replaceWith?: any;
  $redact?: any;
  $unwind?: string | { path: string; includeArrayIndex?: string; preserveNullAndEmptyArrays?: boolean };
  $sort?: Document;
  $skip?: Num;
  $limit?: Num;
  $sample?: { size: Num };
  /** The `_id` is what the documents of a group have in common. With `null` all are one group. */
  $group?: { _id: any; [field: string]: any };
  $bucket?: { groupBy: any; boundaries: readonly any[]; default?: any; output?: Document };
  $bucketAuto?: { groupBy: any; buckets: Num; granularity?: string; output?: Document };
  $sortByCount?: any;
  /** The name of the field that has the number. */
  $count?: string;
  $facet?: { [name: string]: Pipeline };
  $setWindowFields?: { partitionBy?: any; sortBy?: Document; output: Document };
  $densify?: { field: string; partitionByFields?: readonly string[]; range: Document };
  $fill?: { partitionBy?: any; partitionByFields?: readonly string[]; sortBy?: Document; output: Document };
  $lookup?: { from?: string; localField?: string; foreignField?: string; let?: Document; pipeline?: Pipeline; as: string };
  $graphLookup?: {
    from: string; startWith: any; connectFromField: string; connectToField: string; as: string;
    maxDepth?: Num; depthField?: string; restrictSearchWithMatch?: Document;
  };
  $unionWith?: string | { coll?: string; pipeline?: Pipeline };
  $geoNear?: Document;
  /** Documents that are written down here, as the first stage in a `$lookup` or `$unionWith` without a collection. */
  $documents?: any;
  $out?: string | { db?: string; coll: string };
  $merge?: string | Document;
}

export type Pipeline = readonly Stage[];

// ---- Options ------------------------------------------------------------------------------------------

export type Direction = 1 | -1 | "asc" | "desc" | "ascending" | "descending";

/** `{ age: -1, name: 1 }`, `"name"`, `["name", "age"]`, `["age", "desc"]` or `[["age", "desc"], ["name", "asc"]]`. */
export type Sort<T = Document> =
  | ({ [K in keyof T]?: Direction } & { _id?: Direction } & Paths<T, Direction>)
  | string
  | readonly (string | readonly [field: string, direction: Direction])[];

/** Fields to keep, `{ name: 1 }`, to leave out, `{ secret: 0 }`, or to compute, `{ total: { $add: ["$a", "$b"] } }`. */
export type Projection<T = Document> = { [K in keyof T | "_id"]?: any } & { [field: string]: any };

type Yes = 1 | true;
type No = 0 | false;
type Head<K> = K extends `${infer H}.${string}` ? H : K;
type Named<P, V> = { [K in keyof P]: P[K] extends V ? K : never }[keyof P];
type Kept<P> = Exclude<keyof P, "_id" | Named<P, No | { $slice: any }>>;
type IdShown<P> = P extends { _id: No } ? never : "_id";

/** What a projection leaves of a document, as far as the projection is known when it is compiled. */
export type Projected<T, P> = string extends keyof P
  ? Partial<WithId<T>>
  : [Kept<P>] extends [never]
    ? P extends { _id: Yes } ? Pick<WithId<T>, "_id" & keyof WithId<T>> : LeftOut<WithId<T>, P>
    : Pick<WithId<T>, (Extract<Kept<P>, Named<P, Yes>> | IdShown<P>) & keyof WithId<T>> & {
        [K in Exclude<Head<Exclude<Kept<P>, Named<P, Yes> & keyof T>>, never> & string]: any;
      };

type LeftOut<D, P> = [keyof P] extends [never]
  ? D
  : { [K in keyof D as K extends Named<P, No> | Head<Extract<keyof P, `${string}.${string}`>> ? never : K]: D[K] } & {
      [K in Head<Extract<keyof P, `${string}.${string}`>> & string]: any;
    };

export interface FindOptions<T, P = Projection<T>> {
  sort?: Sort<T>;
  skip?: number;
  /** 0 is none. */
  limit?: number;
  projection?: P;
  /** Meteor's name for `projection`. */
  fields?: P;
  /** `false` keeps a computation of Meteor's Tracker from running again. */
  reactive?: boolean;
}

export interface UpdateOptions {
  /** Inserts a document if none is found: what the selector says of it, updated. */
  upsert?: boolean;
  /** What `$[x]` in a path stands for: `[{ "x.done": false }]`. */
  arrayFilters?: readonly Document[];
}

export interface FindOneAndUpdateOptions<T, P = Projection<T>> extends UpdateOptions {
  sort?: Sort<T>;
  projection?: P;
  /** The document as it was, which is what you get without this, or as it is now. */
  returnDocument?: "before" | "after";
}

export interface CollectionOptions {
  /** Makes the `_id` of a document that has none. Without this it is a string of 17 characters, as in Meteor. */
  generateId?: () => unknown;
  /** Refuses what does not match it, usually a `{ $jsonSchema: … }`. */
  validator?: Document;
  /** Gives every 64-bit integer back as a bigint. Without this it is a number wherever that is exact. */
  useBigInt64?: boolean;
  /** Meteor's Tracker, whose computations then run again when what they have read changes. */
  tracker?: Tracker;
}

export interface Tracker {
  readonly active: boolean;
  readonly Dependency: new () => { depend(): unknown; changed(): void };
  onInvalidate(callback: () => void): void;
}

export interface IndexOptions {
  name?: string;
  unique?: boolean;
  sparse?: boolean;
  partialFilterExpression?: Document;
  /** Remembered, and that is all: nothing expires here. */
  expireAfterSeconds?: number;
  /** Of an index on `$**`: the paths that it has, or those that it does not have. */
  wildcardProjection?: { [path: string]: 0 | 1 | boolean };
  /** Of a `"2d"` index: from where to where its plane goes, -180 and 180 if nothing is said. */
  min?: number;
  max?: number;
  /** Remembered as well, for such an index and for a `"2dsphere"`: a place is always kept as exactly as an index can. */
  bits?: number;
  "2dsphereIndexVersion"?: number;
}

// ---- Results ----------------------------------------------------------------------------------------------

export interface InsertOneResult<I = any> { acknowledged: true; insertedId: I }
export interface InsertManyResult<I = any> { acknowledged: true; insertedCount: number; insertedIds: { [index: number]: I } }
export interface DeleteResult { acknowledged: true; deletedCount: number }
export interface UpdateResult<I = any> {
  acknowledged: true;
  matchedCount: number;
  modifiedCount: number;
  upsertedCount: number;
  upsertedId: I | null;
}

/** What a pipeline finds. It runs each time that this is read. */
export interface Results<D> extends Iterable<D> {
  fetch(): D[];
  toArray(): D[];
  forEach(f: (doc: D, index: number, results: this) => void, self?: unknown): void;
  map<R>(f: (doc: D, index: number, results: this) => R, self?: unknown): R[];
}

export interface ObserveCallbacks<D> {
  added?(doc: D): void;
  addedAt?(doc: D, index: number, before: any): void;
  changed?(doc: D, old: D): void;
  changedAt?(doc: D, old: D, index: number): void;
  removed?(old: D): void;
  removedAt?(old: D, index: number): void;
  movedTo?(doc: D, from: number, to: number, before: any): void;
}

export interface ObserveChangesCallbacks<D, I = any> {
  added?(id: I, fields: Partial<D>): void;
  addedBefore?(id: I, fields: Partial<D>, before: I | null): void;
  /** The fields that changed, and those that are gone as `undefined`. */
  changed?(id: I, fields: Partial<D>): void;
  movedBefore?(id: I, before: I | null): void;
  removed?(id: I): void;
}

/** What a query finds. It runs each time that this is read. */
export interface Cursor<T, D = WithId<T>> extends Iterable<D> {
  sort(sort: Sort<T>): this;
  sort(field: string, direction: Direction): this;
  skip(count: number): this;
  limit(count: number): this;
  project<const P extends Projection<T>>(projection: P): Cursor<T, Projected<T, P>>;

  fetch(): D[];
  toArray(): D[];
  forEach(f: (doc: D, index: number, cursor: this) => void, self?: unknown): void;
  map<R>(f: (doc: D, index: number, cursor: this) => R, self?: unknown): R[];
  /** How many there are, within `skip` and `limit`. */
  count(): number;
  /** How they are found: by an index the `stage` is `IXSCAN`, by the `_id` it is `IDHACK`, and `COLLSCAN` is a look at every document. */
  explain(): { queryPlanner: { winningPlan: { stage: string } & Document } };

  /**
   * Calls the listener with the documents, now and after every write that changes them. Each time it is a new array, in which a
   * document that did not change is the same object as before. Returns what ends it.
   */
  subscribe(listener: (docs: D[]) => void): () => void;

  /** Tells of whole documents, first those that there are and then every change. */
  observe(callbacks: ObserveCallbacks<D>): { stop(): void };

  /** Tells of the fields that changed. */
  observeChanges(callbacks: ObserveChangesCallbacks<D, IdOf<T>>): { stop(): void };
}

// ---- Collections ---------------------------------------------------------------------------------------------

/** Anything but a promise. */
type AtOnce<R> = R extends PromiseLike<any> ? never : R;

/**
 * A MongoDB collection in memory. Everything happens at once, without a promise; an `await` does no harm.
 *
 *     const people = new Collection<{ name: string; age: number }>("people");
 *     people.insert({ name: "Ada", age: 36 });
 *     people.find({ age: { $gt: 30 } }, { sort: { name: 1 } }).fetch();
 */
export class Collection<T extends Document = Document> {
  constructor(name?: string | null, options?: CollectionOptions);
  readonly name: string | null;

  find<const P extends Projection<T> = {}>(): Cursor<T, Projected<T, P>>;
  find<const P extends Projection<T> = {}>(selector: Selector<T>, options?: FindOptions<T, P>): Cursor<T, Projected<T, P>>;
  findOne<const P extends Projection<T> = {}>(): Projected<T, P> | null;
  findOne<const P extends Projection<T> = {}>(selector: Selector<T>, options?: FindOptions<T, P>): Projected<T, P> | null;
  countDocuments(selector?: Selector<T>, options?: Pick<FindOptions<T>, "skip" | "limit">): number;
  estimatedDocumentCount(): number;
  distinct<K extends keyof WithId<T> & string>(field: K, selector?: Selector<T>): (WithId<T>[K] extends readonly (infer E)[] ? E : WithId<T>[K])[];
  distinct(path: `${Names<T>}.${string}`, selector?: Selector<T>): any[];
  /** Runs a pipeline. `$lookup`, `$unionWith`, `$out` and `$merge` know the other collections of its {@link Database}. */
  aggregate<R = Document>(pipeline: Pipeline): Results<R>;

  /** Returns the `_id`. The document that you give is not changed. */
  insert(doc: Insert<T>): IdOf<T>;
  /** Changes the first document that is found, or with `multi` all of them, and returns how many it found. */
  update(selector: Selector<T>, change: Update<T> | Insert<T>, options?: UpdateOptions & { multi?: boolean }): number;
  upsert(selector: Selector<T>, change: Update<T> | Insert<T>, options?: Omit<UpdateOptions, "upsert"> & { multi?: boolean }): { numberAffected: number; insertedId?: IdOf<T> };
  /** Removes all documents that are found, and returns how many. */
  remove(selector: Selector<T>): number;

  insertOne(doc: Insert<T>): InsertOneResult<IdOf<T>>;
  insertMany(docs: readonly Insert<T>[], options?: { ordered?: boolean }): InsertManyResult<IdOf<T>>;
  updateOne(selector: Selector<T>, change: Update<T>, options?: UpdateOptions & { sort?: Sort<T> }): UpdateResult<IdOf<T>>;
  updateMany(selector: Selector<T>, change: Update<T>, options?: UpdateOptions): UpdateResult<IdOf<T>>;
  replaceOne(selector: Selector<T>, doc: Insert<T>, options?: Pick<UpdateOptions, "upsert"> & { sort?: Sort<T> }): UpdateResult<IdOf<T>>;
  deleteOne(selector: Selector<T>): DeleteResult;
  deleteMany(selector: Selector<T>): DeleteResult;
  findOneAndUpdate<const P extends Projection<T> = {}>(selector: Selector<T>, change: Update<T>, options?: FindOneAndUpdateOptions<T, P>): Projected<T, P> | null;
  findOneAndReplace<const P extends Projection<T> = {}>(selector: Selector<T>, doc: Insert<T>, options?: Omit<FindOneAndUpdateOptions<T, P>, "arrayFilters">): Projected<T, P> | null;
  findOneAndDelete<const P extends Projection<T> = {}>(selector: Selector<T>, options?: { sort?: Sort<T>; projection?: P }): Projected<T, P> | null;

  /** Runs `work`, which cannot be async. If it throws, nothing of it has happened. Live queries hear of all its writes at once. */
  transaction<R>(work: () => AtOnce<R>): R;

  /** Returns the name of the index. It serves equality, ranges, `$in`, `$or` and sorting, as in MongoDB, and a `unique` one refuses a second document with the same key. */
  createIndex(keys: Sort<T> | { [field: string]: Direction | string }, options?: IndexOptions): string;
  createIndexes(indexes: readonly (IndexOptions & { key: { [field: string]: Direction | string } })[]): string[];
  dropIndex(name: string): void;
  indexes(): { v: number; key: Document; name: string; unique?: boolean; sparse?: boolean; [option: string]: any }[];
}

/** Collections that know each other by name: for `$lookup` and its like, for `$out` and `$merge`, and for transactions. */
export class Database {
  /** The options are for all of its collections. */
  constructor(options?: CollectionOptions);
  /**
   * The collection of this name, with the same documents each time. The options are for what goes through the one that you get, except
   * for the `validator`, which is the collection's.
   */
  collection<T extends Document = Document>(name: string, options?: CollectionOptions): Collection<T>;
  /** Runs `work`, which cannot be async. If it throws, nothing of it has happened. Live queries hear of all its writes at once. */
  transaction<R>(work: () => AtOnce<R>): R;
}

// ---- Without a collection -----------------------------------------------------------------------------------------

/** Whether a selector finds a document. */
export function matches<T = Document>(selector: Selector<T>, doc: T): boolean;

/** The same as a function, for many: `docs.filter(matcher({ age: { $gte: 18 } }))`. */
export function matcher<T = Document>(selector: Selector<T>): (doc: T) => boolean;

interface Big {
  /** Gives every 64-bit integer back as a bigint. Without this it is a number wherever that is exact. */
  useBigInt64?: boolean;
}

/** What a selector finds in an array. Without a projection these are the very objects that you gave. */
export function find<T>(docs: Iterable<T>, selector: Selector<T>, options?: Omit<FindOptions<T>, "projection" | "fields" | "reactive">): T[];
export function find<T, const P extends Projection<T>>(docs: Iterable<T>, selector: Selector<T>, options: Omit<FindOptions<T, P>, "fields" | "reactive"> & Big): Projected<T, P>[];

/** The document after an update, as a new object. The `selector` says which element `$` stands for. */
export function applyUpdate<T extends object>(doc: T, change: Update<T> | T, options?: { arrayFilters?: readonly Document[]; selector?: Selector<T> } & Big): T;

/** The same objects in a new array, in MongoDB's order, which has one for values of different types too. */
export function sort<T>(docs: Iterable<T>, order: Sort<T>): T[];

/** What a projection leaves of a document. The `selector` says which element `$` stands for. */
export function project<T extends object, const P extends Projection<T>>(doc: T, projection: P, options?: { selector?: Selector<T> } & Big): Projected<T, P>;

/** Runs a pipeline over an array. The `collections` are for `$lookup` and its like. */
export function aggregate<R = Document>(docs: Iterable<object>, pipeline: Pipeline, options?: { collections?: { [name: string]: readonly object[] } } & Big): R[];

/** MongoDB's order of two values, for `Array.prototype.sort`: null, numbers, strings, objects, arrays, bytes, ids, booleans, dates. */
export function compare(a: unknown, b: unknown): number;

// ---- Values --------------------------------------------------------------------------------------------------------------

/** Text that loses nothing: dates, ids and all other types stay what they are. */
export const EJSON: {
  /** As `JSON.stringify`. With `relaxed: false` it also says whether a number is an int, a long or a double. */
  stringify(value: unknown, options?: { relaxed?: boolean }): string;
  stringify(value: unknown, replacer: ((this: any, key: string, value: any) => any) | readonly (string | number)[] | null | undefined, space?: string | number, options?: { relaxed?: boolean }): string;
  parse<V = any>(text: string, options?: Big): V;
  /** The same without the text: from values to what `JSON.stringify` can write, and back. */
  serialize(value: unknown, options?: { relaxed?: boolean }): any;
  deserialize<V = any>(json: unknown, options?: Big): V;
  /** A copy that shares nothing. */
  clone<V>(value: V): V;
  /** As MongoDB compares, for which the order of the fields matters. */
  equals(a: unknown, b: unknown): boolean;
};

/** Has documents come with the classes of a `bson` package from the start: `import * as bson from "bson"; setClasses(bson)`. */
export function setClasses(bson: { [name: string]: any }): void;

export class ObjectId {
  /** From 24 hexadecimal digits, or a new one. */
  constructor(hex?: string | { toString(): string });
  static isValid(id: unknown): boolean;
  readonly hex: string;
  readonly _bsontype: "ObjectId";
  getTimestamp(): Date;
  equals(other: unknown): boolean;
  toHexString(): string;
  toString(): string;
  toJSON(): string;
}

export class Decimal128 {
  constructor(digits: string);
  readonly digits: string;
  readonly _bsontype: "Decimal128";
  toString(): string;
  toJSON(): { $numberDecimal: string };
}

/** A number that is a double even if it is whole. It comes back as a number. */
export class Double {
  constructor(value: number);
  readonly value: number;
  readonly _bsontype: "Double";
  valueOf(): number;
  toJSON(): number;
}

/** Bytes of a kind of their own. A plain `Uint8Array` is of kind 0. */
export class Binary {
  constructor(buffer: Uint8Array, subtype?: number);
  readonly buffer: Uint8Array;
  readonly sub_type: number;
  readonly position: number;
  readonly _bsontype: "Binary";
}

export class Timestamp {
  constructor(of: { t: number; i: number });
  readonly t: number;
  readonly i: number;
  readonly _bsontype: "Timestamp";
  /** Both as one number of 64 bits. */
  toString(): string;
}

/** A pattern that JavaScript's own RegExp cannot hold. */
export class BSONRegExp {
  constructor(pattern: string, options?: string);
  readonly pattern: string;
  readonly options: string;
  readonly _bsontype: "BSONRegExp";
}

export class Code {
  constructor(code: string | Function, scope?: Document | null);
  readonly code: string;
  readonly scope: Document | null;
  readonly _bsontype: "Code";
}

export class MinKey { readonly _bsontype: "MinKey" }
export class MaxKey { readonly _bsontype: "MaxKey" }

/** What MongoDB refuses is refused here too, with its number: 11000 for a second document with the same key. */
export class MongoError extends Error {
  constructor(message: string, code?: number);
  readonly code: number;
  /** With 11000 the keys of the index, `{ email: 1 }`, and what is there already, `{ email: "ada@example.com" }`. */
  readonly keyPattern?: Document;
  readonly keyValue?: Document;
  /** From `insertMany`: what was refused, how many went in, and their ids. */
  readonly writeErrors?: { index: number; code: number; errmsg: string }[];
  readonly insertedCount?: number;
  readonly insertedIds?: { [index: number]: any };
}
