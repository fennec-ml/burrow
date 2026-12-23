// With the classes of the real `bson` package, in the project that package.mjs makes.

import { deepStrictEqual as same, equal, ok } from "node:assert/strict";
import * as bson from "bson";
import { applyUpdate, Collection, compare, EJSON, matches, ObjectId, setClasses } from "@fennec-ml/burrow";

const c = new Collection("c", { generateId: () => new bson.ObjectId() });
const kept = (value) => c.findOne(c.insert({ value })).value;

const values = [
  new bson.ObjectId(), new bson.Decimal128("1.50"), new bson.Timestamp({ t: 5, i: 7 }), new bson.Binary(new Uint8Array([1, 2]), 5), new bson.UUID(),
  new bson.Code("f"), new bson.Code("f", { a: 1 }), new bson.BSONRegExp("a", "x"), new bson.MinKey(), new bson.MaxKey(),
];
for (const value of values) {
  const back = kept(value);
  equal(back._bsontype, value._bsontype);
  ok(back instanceof (value instanceof bson.UUID ? bson.Binary : value.constructor), value._bsontype);
  equal(compare(back, value), 0);
  // the two packages write the same text and read it alike
  equal(EJSON.stringify(value, { relaxed: false }), bson.EJSON.stringify(value, { relaxed: false }));
  equal(compare(bson.EJSON.parse(EJSON.stringify({ value }, { relaxed: false })), { value }), 0);
}
same([kept(new bson.Long(5)), kept(bson.Long.fromString("-5")), kept(bson.Long.MAX_VALUE), kept(new bson.Int32(5)), kept(new bson.Double(5))], [5, -5, 2n ** 63n - 1n, 5, 5]);
ok(matches({ a: { $type: "long" } }, { a: new bson.Long(5) }) && matches({ a: { $type: "double" } }, { a: new bson.Double(5) }));

const id = new bson.ObjectId();
ok(matches({ _id: id }, { _id: new ObjectId(id.toHexString()) }) && c.findOne(c.insert({ _id: id })) && c.findOne(new ObjectId(String(id))));
same(applyUpdate({ _id: id }, { $set: { a: 1 } }), { _id: id, a: 1 });
setClasses(bson);

// documents as the driver sends them, with every kind of number
const doc = { _id: id, n: 5, big: 3e9, d: 0.1, none: -0, at: new Date(0), old: new Date(-1), re: /a/i, text: "Grüße 🦊", list: [null, true, { a: [] }], uuid: new bson.UUID() };
const sent = bson.deserialize(bson.serialize(doc));
equal(compare(sent, doc), 0);
equal(EJSON.stringify(sent), bson.EJSON.stringify(sent));
// bson writes 3e9 as a long there, though it sends it as a double
equal(EJSON.stringify({ ...sent, big: 1 }, { relaxed: false }), bson.EJSON.stringify({ ...sent, big: 1 }, { relaxed: false }));
same(bson.serialize(c.findOne(c.insert({ ...doc, _id: 1 }))), bson.serialize({ ...doc, _id: 1 }));
