// What the compiler has to know, and what it has to refuse. It is only compiled, by package.mjs.

import {
  aggregate, applyUpdate, Collection, compare, Database, Decimal128, EJSON, find, matcher, matches, MongoError, ObjectId, project, sort,
  type Cursor, type Document, type Filter, type UpdateFilter, type WithId,
} from "@fennec-ml/burrow";

type Same<A, B> = (<X>() => X extends A ? 1 : 2) extends <X>() => X extends B ? 1 : 2 ? true : false;
type Flat<T> = T extends (infer E)[] ? Flat<E>[] : T extends object ? { [K in keyof T]: T[K] } : T;
/** The type of the value is exactly this. */
const is = <Wanted>() => <Given>(_value: Given, ..._same: Same<Flat<Given>, Flat<Wanted>> extends true ? [] : [never]) => {};

interface Person {
  name: string;
  age: number;
  email?: string;
  born?: Date;
  tags: string[];
  address: { city: string; zip: string };
  friends?: { name: string; since: number }[];
}

const people = new Collection<Person>("people");
const ada = { name: "Ada", age: 36, tags: ["math"], address: { city: "London", zip: "W1" } };

// ---- documents and their _id

is<string>()(people.insert(ada));
people.insert({ _id: "ada", ...ada });
is<(Person & { _id: string }) | null>()(people.findOne("ada"));
// @ts-expect-error there is no such field
people.insert({ ...ada, nmae: "Ada" });
// @ts-expect-error the age is missing
people.insert({ name: "Ada", tags: [], address: ada.address });

interface Task { _id: ObjectId; text: string; done?: boolean }
const tasks = new Collection<Task>("tasks", { generateId: () => new ObjectId() });
is<ObjectId>()(tasks.insert({ text: "write" }));
is<Task | null>()(tasks.findOne(new ObjectId()));
// @ts-expect-error the _id is an ObjectId
tasks.findOne("abc");

interface Row { _id: number; value: string }
const rows = new Collection<Row>("rows");
is<number>()(rows.insert({ _id: 1, value: "a" }));
// @ts-expect-error nobody makes a number
rows.insert({ value: "a" });

// anything goes where nothing is said
const anything = new Collection("anything");
anything.insert({ whatever: 1 });
anything.find({ "a.b": 1, c: { $gt: 1 } }).fetch()[0]?.d.e;

// ---- selectors

people.find({ age: { $gt: 30, $lte: 60 }, name: /^A/, "address.city": "London", tags: "math" });
people.find({ tags: { $all: ["math"], $size: 1 }, friends: { $elemMatch: { name: "Grace", since: { $lt: 1900 } } } });
people.find({ $or: [{ age: 1 }, { name: { $in: ["Ada", /^G/] } }], email: null, born: { $exists: false } });
people.find({ email: { $not: /@x\.de$/ }, age: { $mod: [2, 0] }, born: { $lt: new Date() } });
people.find(undefined);
// @ts-expect-error there is no such field
people.find({ nmae: "Ada" });
// @ts-expect-error an age is a number
people.find({ age: "36" });
// @ts-expect-error there is no such operator
people.find({ age: { $greater: 1 } });
// @ts-expect-error an element is a string
people.find({ tags: 1 });
// @ts-expect-error a name is always there
people.find({ name: null });
people.find({ "friends.name": "Grace", "tags.0": "math" });
// @ts-expect-error a path begins with a field
people.find({ "adress.city": "London" });
type Shape = { kind: "circle"; middle: { x: number } } | { kind: "line"; ends: { x: number }[] };
new Collection<Shape>("shapes").find({ $or: [{ "middle.x": 1 }, { "ends.x": 1 }] });
const adults: Filter<Person> = { age: { $gte: 18 } };
people.find(adults);

// ---- projections

is<Cursor<Person>>()(people.find());
is<{ name: string; _id: string }[]>()(people.find({}, { projection: { name: 1 } }).fetch());
is<{ name: string; email?: string }[]>()(people.find({}, { projection: { name: 1, email: true, _id: 0 } }).fetch());
is<{ name: string; _id: string }[]>()(people.find({}, { fields: { name: 1 } }).fetch());
is<{ name: string; _id: string } | null>()(people.findOne({}, { projection: { name: 1 } }));
is<Omit<Person, "tags" | "friends"> & { _id: string }>()(people.find({}, { projection: { tags: 0, friends: 0 } }).fetch()[0]!);
is<Person>()(people.find({}, { projection: { _id: 0 } }).fetch()[0]!);
is<{ name: string; _id: string }[]>()(people.find().project({ name: 1 }).fetch());
people.find({}, { projection: { name: 1, years: { $add: ["$age", 1] }, "address.city": 1 } }).map((p) => [p.name.length, p.years, p.address.city]);
// @ts-expect-error it was left out
people.findOne({}, { projection: { name: 1 } })?.age;
is<Person>()(people.find({}, { projection: { _id: 0 } }).map((p) => p)[0]!);

// ---- updates

people.updateOne({ name: "Ada" }, { $set: { age: 37, "address.zip": "W2" }, $push: { tags: "code" }, $unset: { email: "" } });
people.updateMany({}, { $inc: { age: 1 }, $addToSet: { tags: { $each: ["a", "b"] } }, $currentDate: { born: true } });
people.update("ada", { $pull: { friends: { since: { $lt: 1900 } }, tags: "math" } }, { multi: true });
people.updateOne({}, { $push: { friends: { $each: [{ name: "Grace", since: 1950 }], $slice: -5, $sort: { since: -1 } } } }, { upsert: true });
people.updateOne({}, [{ $set: { age: { $add: ["$age", 1] } } }]);
people.replaceOne({ name: "Ada" }, ada, { upsert: true });
// @ts-expect-error an age is a number
people.updateOne({}, { $set: { age: "37" } });
// @ts-expect-error a name cannot be counted up
people.updateOne({}, { $inc: { name: 1 } });
// @ts-expect-error a name is no array
people.updateOne({}, { $push: { name: "x" } });
// @ts-expect-error a tag is a string
people.updateOne({}, { $push: { tags: 1 } });
// @ts-expect-error a whole document is for replaceOne
people.updateOne({}, { name: "Ada" });
// @ts-expect-error a path begins with a field
people.updateOne({}, { $set: { "adress.city": "London" } });
// @ts-expect-error an update has no groups
people.updateOne({}, [{ $group: { _id: null } }]);
const birthday: UpdateFilter<Person> = { $inc: { age: 1 } };
people.updateOne("ada", birthday);
is<{ age: number; _id: string } | null>()(people.findOneAndUpdate("ada", birthday, { returnDocument: "after", projection: { age: 1 } }));

// ---- cursors

for (const person of people.find()) person.name.toUpperCase();
is<number[]>()(people.find({}, { sort: { age: -1, name: "asc" }, skip: 1, limit: 2 }).map((p, i) => p.age + i));
people.find().sort("age", "desc").sort([["age", 1]]).limit(3).forEach((p) => p.tags);
const stop: () => void = people.find(adults).subscribe((docs) => docs.map((p) => p.address.city));
stop();
people.find().observe({ addedAt: (doc, i, before) => [doc.name, i, before], changed: (now, old) => now.age - old.age }).stop();
people.find().observeChanges({ added: (id, fields) => [id.length, fields.name?.length], changed: (id, { age }) => age, removed: (id) => id }).stop();
is<string[]>()(people.distinct("name"));
is<string[]>()(people.distinct("tags"));
is<string>()(people.find().explain().queryPlanner.winningPlan.stage);

// ---- pipelines, databases and transactions

const byCity = people.aggregate<{ _id: string; n: number }>([{ $group: { _id: "$address.city", n: { $sum: 1 } } }]);
is<{ _id: string; n: number }[]>()(byCity.toArray());
const made = [{ $match: { age: { $gt: 1 } } }, { $sort: { age: -1 } }, { $limit: 5 }, { $unwind: "$tags" }], given: Document[] = made;
for (const pipeline of [made, given, [...(ada.age ? [{ $skip: 1 }] : []), { $facet: { all: made } }]]) people.aggregate(pipeline);
people.aggregate([{ $lookup: { from: "cities", localField: "address.city", foreignField: "_id", as: "city" } }, { $count: "n" }] as const);
// @ts-expect-error there is no such stage
people.aggregate([{ $grup: { _id: null } }]);
// @ts-expect-error a group is by something
people.aggregate([{ $group: { n: { $sum: 1 } } }]);
const db = new Database({ useBigInt64: true });
is<Collection<Person>>()(db.collection<Person>("people"));
is<number>()(db.transaction(() => db.collection("a").countDocuments()));
is<void>()(people.transaction(() => { people.remove("ada"); }));
// @ts-expect-error it is over when its function returns
db.transaction(async () => { db.collection("a").insert({}); });

// ---- plain objects

const plain: Person[] = [ada];
is<Person[]>()(plain.filter(matcher<Person>({ age: { $gt: 1 } })));
is<Person[]>()(find(plain, { age: 36 }, { sort: { name: 1 } }));
is<{ name: string }[]>()(find(plain, { age: 36 }, { projection: { name: 1, _id: 0 } }));
is<Person>()(applyUpdate(plain[0]!, { $inc: { age: 1 } }));
is<Person[]>()(sort(plain, { age: 1 }));
is<{ name: string }>()(project(plain[0]!, { name: 1, _id: 0 }));
is<boolean>()(matches({ age: { $gt: 1 } }, { age: 2 }));
is<{ n: number }[]>()(aggregate<{ n: number }>(plain, [{ $count: "n" }]));
[3, "a", null].sort(compare);
is<Person>()(EJSON.clone(ada as Person));

// ---- values and errors

const price: Decimal128 = EJSON.parse('{"$numberDecimal":"1.50"}');
try {
  people.insert({ _id: "ada", ...ada });
} catch (error) {
  if (!(error instanceof MongoError && error.code === 11000 && error.keyValue?.["_id"] === "ada" && String(price) === "1.50")) throw error;
}
const _whole: WithId<Person> = people.findOne("ada")!;
