// What BSON has and JavaScript has nothing for. Each class has the name, the constructor and the main fields of its namesake in the
// `bson` package, and whichever of the two a document was given, it is given back.

import burrow from "./engine.js";

export class ObjectId {
  static ours = true;
  static isValid(id) { return /^[0-9a-f]{24}$/i.test(id); }
  constructor(hex = engine.objectId()) {
    if (!ObjectId.isValid(hex)) throw new TypeError("an ObjectId has 24 hexadecimal digits");
    this.hex = String(hex).toLowerCase();
  }
  get _bsontype() { return "ObjectId"; }
  getTimestamp() { return new Date(parseInt(this.hex.slice(0, 8), 16) * 1000); }
  equals(other) { return String(other) === this.hex; }
  toHexString() { return this.hex; }
  toString() { return this.hex; }
  toJSON() { return this.hex; }
}

export class Decimal128 {
  static ours = true;
  constructor(digits) { this.digits = String(digits); }
  get _bsontype() { return "Decimal128"; }
  toString() { return this.digits; }
  toJSON() { return { $numberDecimal: this.digits }; }
}

/** A number that is a double even if it is whole. It comes back as a number. */
export class Double {
  static ours = true;
  constructor(value) { this.value = Number(value); }
  get _bsontype() { return "Double"; }
  valueOf() { return this.value; }
  toJSON() { return this.value; }
}

export class Binary {
  static ours = true;
  constructor(buffer, subtype = 0) {
    this.buffer = buffer;
    this.sub_type = subtype;
  }
  get _bsontype() { return "Binary"; }
  get position() { return this.buffer.length; }
}

export class Timestamp {
  static ours = true;
  constructor({ t, i }) {
    this.t = t;
    this.i = i;
  }
  get _bsontype() { return "Timestamp"; }
  toString() { return String((BigInt(this.t) << 32n) | BigInt(this.i)); }
}

/** A pattern that JavaScript's own RegExp cannot hold. */
export class BSONRegExp {
  static ours = true;
  constructor(pattern, options = "") {
    this.pattern = pattern;
    this.options = options;
  }
  get _bsontype() { return "BSONRegExp"; }
}

export class Code {
  static ours = true;
  constructor(code, scope = null) {
    this.code = String(code);
    this.scope = scope;
  }
  get _bsontype() { return "Code"; }
}

export class MinKey {
  static ours = true;
  get _bsontype() { return "MinKey"; }
}

export class MaxKey {
  static ours = true;
  get _bsontype() { return "MaxKey"; }
}

/** What MongoDB refuses is refused here too, with its number: 11000 for a second document with the same key. */
export class MongoError extends Error {
  name = "MongoError";
  constructor(message, code, more) {
    super(message);
    Object.assign(this, { code }, more);
  }
}

/** Whoever sees this line in a console has not caught an error, whose message comes next. */
export const refuse = (why, code = 9, more) => { throw new MongoError(why, code, more); };

const classes = { ObjectId, Decimal128, Binary, Timestamp, BSONRegExp, Code, MinKey, MaxKey };

const withClasses = () => {
  Object.assign(burrow.classes, classes, { refuse });
  return burrow;
};

/** What does the work, and makes values of these classes. A bundler can leave it out if nobody calls it. */
export const engine = /* @__PURE__ */ withClasses();

/** Has documents come with the classes of a `bson` package from the start, before the first of them was given. */
export const setClasses = (bson) => {
  for (const name in classes) if (bson[name]) engine.classes[name] = bson[name];
};
