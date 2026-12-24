// What becomes of JavaScript's values on their way in and out, and the functions for objects without a collection.

import { equal, fail, ok, refused, same, test, thrown } from "./check.mjs";
import {
  aggregate, applyUpdate, Binary, BSONRegExp, Code, Collection, compare, Decimal128, Double, EJSON, find, matcher, matches, MaxKey, MinKey, ObjectId,
  project, setClasses, sort, Timestamp,
} from "../../npm/index.js";

const hex = "507f1f77bcf86cd799439011";
const kept = (value, options) => {
  const c = new Collection("c", options);
  c.insert({ _id: 0, value });
  return c.findOne().value;
};

await test("types", () => {
  const types = [
    [5, "int"], [-5, "int"], [2 ** 31 - 1, "int"], [2 ** 31, "double"], [5.5, "double"], [-0, "double"], [NaN, "double"], [Infinity, "double"],
    [5n, "long"], [new Double(5), "double"], [new Decimal128("1.50"), "decimal"], ["a", "string"], [true, "bool"], [null, "null"], [new Date(0), "date"],
    [/a/i, "regex"], [new Uint8Array([1]), "binData"], [new ObjectId(), "objectId"], [new Timestamp({ t: 1, i: 1 }), "timestamp"],
    [new Code("f"), "javascript"], [new MinKey(), "minKey"], [new MaxKey(), "maxKey"], [{}, "object"],
  ];
  for (const [value, type] of types) ok(matches({ value: { $type: type } }, { value }), `${String(value)} is no ${type}`);
  same(aggregate([{ a: [1] }], [{ $project: { type: { $type: "$a" }, none: { $type: "$b" } } }]), [{ type: "array", none: "missing" }]);
});

await test("what goes in comes out", () => {
  const values = [
    0, -0, 5, 2 ** 31, 2 ** 53, 0.1, NaN, -Infinity, "", "a", "Grüße 🦊\0", true, null, new Date(-1), /a.c/ims, new Uint8Array([0, 255]), {}, [], [[1], { a: [null] }],
    new ObjectId(hex), new Decimal128("1.50"), new Timestamp({ t: 4294967295, i: 7 }), new Binary(new Uint8Array([1, 2]), 5), new Code("f"), new Code("f", { a: 1 }),
    new BSONRegExp("a", "x"), new MinKey(), new MaxKey(), { "a.b": 1, $c: 2, "": 3, "ü": 4 },
  ];
  for (const value of values) {
    same(kept(value), value);
    same(EJSON.clone(value), value);
    if (!Object.is(value, -0)) same(EJSON.parse(EJSON.stringify(value)), value); // JSON.stringify(-0) is "0"
    same(EJSON.parse(EJSON.stringify(value, { relaxed: false })), value);
  }
});

await test("a field called __proto__ is only a field", () => {
  const evil = JSON.parse('{"__proto__": {"admin": true}, "constructor": 1}'), back = kept(evil);
  same(Object.keys(back), ["__proto__", "constructor"]);
  equal(back.admin, undefined);
  equal({}.admin, undefined);
  ok(!matches({ toString: { $exists: true } }, {}) && !matches({ "a.length": 1 }, { a: "x" }));
});

await test("long numbers", () => {
  same([kept(5n), kept(-5n), kept(2n ** 53n - 1n), kept(2n ** 53n), kept(-(2n ** 63n))], [5, -5, 2 ** 53 - 1, 2n ** 53n, -(2n ** 63n)]);
  equal(kept(5n, { useBigInt64: true }), 5n);
  equal(EJSON.clone(5n), 5n);
  equal(EJSON.parse('{"$numberLong":"5"}', { useBigInt64: true }), 5n);
  ok(matches({ a: 5 }, { a: 5n }) && matches({ a: 5n }, { a: 5.0 }) && matches({ a: { $gt: 2n ** 53n } }, { a: 2n ** 53n + 1n }));
  same(applyUpdate({ a: 2n ** 60n }, { $inc: { a: 1 } }), { a: 2n ** 60n + 1n });
  refused(2, () => kept(2n ** 63n));
});

await test("letters that a pattern names by number, which bun and some minifiers do with all that are not ASCII", () => {
  ok(matches({ a: /^\u00f6\uD83D\uDE00$/ }, { a: "ö😀" }) && matches({ a: /^\u{1F600}$/u }, { a: "😀" }));
  ok(matches({ a: /^a\u002eb$/ }, { a: "a.b" }) && !matches({ a: /^a\u002eb$/ }, { a: "axb" }) && matches({ a: /^[\u005d]$/ }, { a: "]" }));
  ok(matches({ a: /^\\u0041$/ }, { a: "\\u0041" }));
  refused(51091, () => matches({ a: { $regex: "\\u0041" } }, {})); // MongoDB does not know them
});

await test("what is no value of MongoDB's", () => {
  same(kept({ a: undefined, f() {}, [Symbol("s")]: 1, b: 1 }), { b: 1 });
  same(kept([undefined, () => 1]), [null, null]);
  same(kept(new Map([["a", new Set([1, 2])]])), { a: [1, 2] });
  same(kept(new (class { toBSON() { return { a: 1 }; } })()), { a: 1 });
  same(kept([new String("a"), new Number(5), new Boolean(false)]), ["a", 5, false]);
  same(kept(new (class Point { x = 1; #y = 2; get y() { return this.#y; } })()), { x: 1 });
  same(kept(Object.create(null, { a: { value: 1, enumerable: true } })), { a: 1 });
  refused(2, () => kept(new Date(NaN)));
  const endless = {};
  endless.self = endless;
  refused(15, () => kept(endless));
});

// ---- ids

await test("ObjectId", () => {
  const id = new ObjectId();
  equal(id.toString().length, 24);
  ok(Math.abs(id.getTimestamp() - Date.now()) < 2000);
  ok(id.equals(new ObjectId(id.toHexString())) && id.equals(String(id)) && !id.equals(new ObjectId()) && !id.equals(null));
  equal(JSON.stringify({ id: new ObjectId(hex.toUpperCase()) }), `{"id":"${hex}"}`);
  ok(ObjectId.isValid(hex) && !ObjectId.isValid("5") && !ObjectId.isValid(5));
  ok(thrown(() => new ObjectId("5")) instanceof TypeError);
});

// ---- text

await test("EJSON", () => {
  const doc = { id: new ObjectId(hex), n: 5, d: new Double(5), l: 5n, at: new Date(0), old: new Date(-1), p: new Decimal128("1.5"), b: new Uint8Array([1]), r: /a/i };
  equal(EJSON.stringify(doc),
    `{"id":{"$oid":"${hex}"},"n":5,"d":5,"l":5,"at":{"$date":"1970-01-01T00:00:00Z"},"old":{"$date":{"$numberLong":"-1"}},` +
    `"p":{"$numberDecimal":"1.5"},"b":{"$binary":{"base64":"AQ==","subType":"00"}},"r":{"$regularExpression":{"pattern":"a","options":"i"}}}`);
  equal(EJSON.stringify({ n: 5, d: new Double(5), l: 5n, at: new Date(0) }, { relaxed: false }),
    '{"n":{"$numberInt":"5"},"d":{"$numberDouble":"5.0"},"l":{"$numberLong":"5"},"at":{"$date":{"$numberLong":"0"}}}');
  equal(EJSON.stringify({ a: [1] }, null, 2), JSON.stringify({ a: [1] }, null, 2));
  equal(EJSON.stringify({ a: 1 }, null, 0, { relaxed: false }), '{"a":{"$numberInt":"1"}}');
  equal(EJSON.stringify({ a: 1, b: 2 }, ["b"]), '{"b":2}');
  same(EJSON.parse('{"at":{"$date":"2026-12-23T01:02:03.5Z"},"$x":1}'), { at: new Date("2026-12-23T01:02:03.500Z"), $x: 1 });
  same(EJSON.deserialize(EJSON.serialize(doc)), { ...doc, d: 5, l: 5 });
  equal(EJSON.clone(undefined), undefined);
  ok(EJSON.equals({ a: 5 }, { a: new Double(5) }) && !EJSON.equals({ a: 1, b: 2 }, { b: 2, a: 1 }));
  same(EJSON.parse('{"$date":1700000000000}'), new Date(1700000000000));
  ok(thrown(() => EJSON.parse("{")) instanceof SyntaxError);
  for (const text of ['{"$numberInt":"five"}', '{"$oid":"5"}', '{"$date":"soon"}', '{"$numberLong":"5","more":1}']) refused(9, () => EJSON.parse(text));
  refused(72, () => EJSON.stringify(1, { space: 2 }));
});

// ---- without a collection

const docs = [{ n: 3, a: { b: 1 } }, { n: 1, a: { b: 2 } }, { n: 2 }];

await test("matching", () => {
  ok(matches({ n: { $gt: 2 } }, docs[0]) && matches({ "a.b": 1 }, docs[0]) && !matches({ n: 1 }, docs[0]) && !matches(undefined, docs[0]));
  same(docs.filter(matcher({ a: { $exists: true } })), docs.slice(0, 2));
  refused(2, () => matcher({ n: { $gte: 1, $foo: 1 } }));
  refused(14, () => matches({}, 5));
});

await test("finding and sorting gives the objects themselves", () => {
  equal(find(docs, { n: 1 })[0], docs[1]);
  same(find(docs, {}, { sort: { n: 1 }, skip: 1, limit: 1 }), [docs[2]]);
  same(find(new Set(docs), {}, { sort: "n", limit: 2 }), [docs[1], docs[2]]);
  same(find(docs, { n: 1 }, { projection: { "a.b": 1 } }), [{ a: { b: 2 } }]);
  same(sort(docs, { "a.b": -1 }), [docs[1], docs[0], docs[2]]);
  equal(docs[0].n, 3);
  refused(72, () => find(docs, {}, { hint: 1 }));
});

await test("of an object only what is asked for is read", () => {
  const closed = (o, name) => Object.defineProperty(o, name, { enumerable: true, get: () => fail(`${name} is read`) }), line = (n) => closed({ n }, "m");
  const doc = closed({ z: 1, a: closed({ q: 1, p: { r: 2, n: 4 }, o: 3 }, "c"), list: [line(1), 5, line(2), [line(3)]], x: 3 }, "d");
  for (const selector of [{ x: 3 }, { "a.q": 1, "a.p.r": { $gt: 1 } }, { "list.n": 2 }, { list: { $size: 4 } }, { "a.none": null, list: { $exists: true } }])
    ok(matches(selector, doc), JSON.stringify(selector));
  same(sort([doc, { a: { q: 0 } }], { "a.q": 1 }).map((o) => o.a.q), [0, 1]);
  const shown = aggregate([doc], [{ $project: { x: 1, "a.o": 1, "a.p.r": 1, "a.q": 1, z: 1, n: { $size: "$list" }, sum: { $sum: "$list.n" } } }]);
  equal(JSON.stringify(shown), '[{"z":1,"a":{"q":1,"p":{"r":2},"o":3},"x":3,"n":4,"sum":3}]');
});

await test("nor what is in itself, or in what it is made from", () => {
  const round = { name: "round", list: [] };
  round.self = round;
  round.list.push(round.list);
  ok(matches({ name: "round", list: { $size: 1 } }, { ...round, list: [1] }));
  refused(15, () => matches({ "list.a": 1 }, round));
  same(aggregate([Object.assign(Object.create(null), { a: 1 })], [{ $project: { a: 1, b: { $type: "$toString" }, c: { $type: "$a.constructor" }, d: { $type: "$__proto__.a" } } }]),
    [{ a: 1, b: "missing", c: "missing", d: "missing" }]);
});

await test("updating", () => {
  const doc = { _id: 1, tags: ["a", "b"], at: new Date(0) }, now = applyUpdate(doc, { $push: { tags: "c" }, $set: { "in.side": 1 } });
  same(now, { _id: 1, tags: ["a", "b", "c"], at: new Date(0), in: { side: 1 } });
  ok(doc.tags.length === 2 && now.at !== doc.at);
  same(applyUpdate(doc, { $set: { "tags.$": "x" } }, { selector: { tags: "b" } }).tags, ["a", "x"]);
  same(applyUpdate(doc, { $set: { "tags.$[t]": "x" } }, { arrayFilters: [{ t: "a" }] }).tags, ["x", "b"]);
  same(applyUpdate(doc, { name: "new" }), { _id: 1, name: "new" });
  same(applyUpdate({ a: 1 }, [{ $set: { b: { $add: ["$a", 1] } } }]), { a: 1, b: 2 });
});

await test("projecting", () => {
  same(project(docs[0], { n: 0 }), { a: { b: 1 } });
  same(project(docs[0], { double: { $multiply: ["$n", 2] } }), { double: 6 });
  same(project({ a: [1, 5, 9] }, { "a.$": 1 }, { selector: { a: { $gt: 4 } } }), { a: [5] });
});

await test("pipelines", () => {
  same(aggregate(docs, [{ $group: { _id: null, n: { $sum: "$n" } } }]), [{ _id: null, n: 6 }]);
  const cities = [{ _id: 1, name: "Bonn" }];
  same(aggregate(docs, [{ $match: { n: 1 } }, { $lookup: { from: "cities", localField: "n", foreignField: "_id", as: "city" } }], { collections: { cities } }),
    [{ ...docs[1], city: cities }]);
  const berlin = { $dateToString: { date: "$at", format: "%Y-%m-%d %H:%M", timezone: "Europe/Berlin" } };
  same(aggregate([{ at: new Date("2026-07-01T00:00:00Z") }, { at: new Date("2026-12-23T00:00:00Z") }], [{ $project: { at: berlin } }]),
    [{ at: "2026-07-01 02:00" }, { at: "2026-12-23 01:00" }]);
  refused(40324, () => aggregate(docs, [{ $foo: 1 }]));
  refused(14, () => aggregate(docs, { $match: {} }));
  refused(72, () => aggregate(docs, [{ $out: "others" }]));
});

await test("the order of all values", () => {
  const ordered = [new MinKey(), null, -1, 1, 1.5, 2n, new Decimal128("3"), "", "a", "b", {}, { a: 1 }, [], [1], new Uint8Array(), new ObjectId(hex), false, true, new Date(0), /a/, new MaxKey()];
  same([...ordered].reverse().sort(compare), ordered);
});

// ---- the classes of another package, last because they stay

/** As the `bson` package has them, whichever version it is. */
const foreign = () => {
  class Foreign { get [Symbol.for("@@mdb.bson.version")]() { return 7; } }
  return {
    ObjectId: class ObjectId extends Foreign { _bsontype = "ObjectId"; constructor(id) { super(); this.id = id; } toHexString() { return this.id; } },
    Decimal128: class Decimal128 extends Foreign { _bsontype = "Decimal128"; constructor(s) { super(); this.s = s; } toString() { return this.s; } },
    Long: class Long extends Foreign { _bsontype = "Long"; constructor(text) { super(); this.text = text; } toString() { return this.text; } },
    Int32: class Int32 extends Foreign { _bsontype = "Int32"; constructor(value) { super(); this.value = value; } },
    Double: class Double extends Foreign { _bsontype = "Double"; constructor(value) { super(); this.value = value; } },
    Binary: class Binary extends Foreign {
      _bsontype = "Binary";
      constructor(buffer, sub_type) { super(); this.buffer = buffer; this.sub_type = sub_type; this.position = buffer.length; }
    },
  };
};

await test("the class that was given is given back", () => {
  const bson = foreign(), id = new bson.ObjectId(hex);
  equal(kept(new ObjectId(hex)).constructor, ObjectId);
  equal(kept(id).constructor, bson.ObjectId);
  equal(kept(new ObjectId(hex)).constructor, bson.ObjectId);
  ok(matches({ _id: id }, { _id: new ObjectId(hex) }));
  same([kept(new bson.Long("5")), kept(new bson.Long("-1")), kept(new bson.Long("4611686018427387904"))], [5, -1, 2n ** 62n]);
  ok(matches({ a: { $type: "double" } }, { a: new bson.Double(5) }) && matches({ a: { $type: "int" } }, { a: new bson.Int32(5) }));
  same(kept(new bson.Binary(new Uint8Array([1, 2]), 4)), new bson.Binary(new Uint8Array([1, 2]), 4));
  const other = foreign();
  setClasses(other);
  equal(kept(id).constructor, other.ObjectId);
});
