// What a function of a query finds beside JavaScript's own things: the values of BSON, and the helpers that MongoDB has. Written from what a mongod answers,
// and from nothing else.
(function () {
  "use strict";
  const { text, number, upper, lower, hex, purpose, size, type, bsonsize, md5, sleep, valueOf, kinds } = globalThis.native;
  delete globalThis.native;
  // what a mongod has not got either
  const others = ["Reflect", "Atomics", "SharedArrayBuffer", "DisposableStack", "AsyncDisposableStack", "SuppressedError", "queueMicrotask"];
  for (const name of others) delete globalThis[name];
  const [long, int, decimal, id, bytes, stamp, least, greatest, reference, ordinary] = kinds;
  const { keys: keysOf, defineProperty, prototype: anything } = Object, isList = Array.isArray, quoted = JSON.stringify, all = globalThis;

  // like the methods of JavaScript itself: nobody sees them who goes through the names of an object
  const give = (to, methods) => {
    for (const name of own(methods)) {
      const d = Object.getOwnPropertyDescriptor(methods, name);
      d.enumerable = false;
      defineProperty(to, name, d);
    }
    return to;
  };
  const own = (o) => [...Object.getOwnPropertyNames(o), ...Object.getOwnPropertySymbols(o)];
  const kind = (of, name, methods) => { if (name) defineProperty(of, Symbol.toStringTag, { value: name, configurable: true }); return give(of, methods); };
  const refused = (code, text) => { const e = new Error(text); defineProperty(e, "code", { value: code }); return e; };

  // ---- values ---------------------------------------------------------------------------------------

  const spelledLong = (x) => { const t = text(x); return Number.isSafeInteger(number(x)) ? `NumberLong(${t})` : `NumberLong("${t}")`; };
  kind(long, "NumberLong", {
    valueOf, toNumber() { return number(this); }, toString() { return spelledLong(this); }, tojson() { return spelledLong(this); },
    toJSON() { return { $numberLong: text(this) }; },
    get floatApprox() { return number(this); }, get top() { return upper(this); }, get bottom() { return lower(this); },
    get exactValueString() { return text(this); },
    compare(other) { const a = BigInt(text(this)), b = BigInt(text(other)); return a < b ? -1 : a > b ? 1 : 0; },
  });
  kind(int, "NumberInt", {
    valueOf, toNumber() { return number(this); }, toString() { return `NumberInt(${number(this)})`; }, tojson() { return `NumberInt(${number(this)})`; },
    toJSON() { return number(this); },
  });
  const spelledDecimal = (x) => `NumberDecimal("${text(x)}")`;
  kind(decimal, "NumberDecimal", {
    toString() { return spelledDecimal(this); }, tojson() { return spelledDecimal(this); }, toJSON() { return { $numberDecimal: text(this) }; },
    equals(other) { return text(this) === text(NumberDecimal(other)); },
  });
  const spelledId = (x) => `ObjectId("${hex(x)}")`;
  kind(id, "ObjectId", {
    get str() { return hex(this); }, toString() { return spelledId(this); }, tojson() { return spelledId(this); }, toJSON() { return { $oid: hex(this) }; },
    valueOf() { return hex(this); }, getTimestamp() { return new Date(number(this) * 1000); },
    equals(other) { return hex(this) === (type(other) === undefined ? String(other) : hex(other)); }, isObjectId: true,
  });
  give(ObjectId, { fromDate(date) { return ObjectId(Math.floor(date / 1000).toString(16).padStart(8, "0") + "0000000000000000"); } });
  const spelledBytes = (x) => {
    const h = hex(x);
    if (purpose(x) === 4 && size(x) === 16) return `UUID("${[h.slice(0, 8), h.slice(8, 12), h.slice(12, 16), h.slice(16, 20), h.slice(20)].join("-")}")`;
    return `BinData(${purpose(x)},"${text(x)}")`;
  };
  kind(bytes, "BinData", {
    get len() { return size(this); }, get type() { return purpose(this); }, length() { return size(this); }, subtype() { return this.type; },
    base64() { return text(this); },
    hex() { return hex(this); }, toString() { return spelledBytes(this); }, tojson() { return spelledBytes(this); },
    toJSON() { return { $binary: text(this), $type: purpose(this).toString(16).padStart(2, "0") }; },
  });
  const spelledStamp = (x) => `Timestamp(${x.t}, ${x.i})`;
  kind(stamp, "Timestamp", {
    getTime() { return this.t; }, getInc() { return this.i; }, toString() { return spelledStamp(this); },
    toStringIncomparable() { return spelledStamp(this); }, tojson() { return spelledStamp(this); },
    toJSON() { return { $timestamp: { t: this.t, i: this.i } }; },
  });
  for (const [of, name] of [[least, "MinKey"], [greatest, "MaxKey"]]) {
    const short = `{ "$${name[0].toLowerCase()}${name.slice(1)}" : 1 }`;
    kind(of, name, { tojson() { return short; }, toJSON() { return JSON.parse(short); }, toString() { return `[object ${name}]`; } });
    Object.setPrototypeOf(of, Function.prototype);
    defineProperty(of, "constructor", { value: all[name], configurable: true });
  }
  kind(ordinary, "BSON", { _bson: undefined });

  function DBRef(ref, id, db) {
    if (!new.target) return db === undefined ? new DBRef(ref, id) : new DBRef(ref, id, db);
    if (typeof ref !== "string") throw refused(2, "DBRef needs a collection as a text");
    this.$ref = ref;
    this.$id = id;
    if (db !== undefined) this.$db = db;
  }
  DBRef.prototype = kind(reference, "DBRef", {
    constructor: DBRef, getRef() { return this.$ref; }, getId() { return this.$id; }, getDb() { return this.$db; }, getCollection() { return this.$ref; },
    fetch() { return db; }, toString() { return this.tojson(); },
    tojson() { return `DBRef(${[this.$ref, this.$id, this.$db].filter((v) => v !== undefined).map((v) => tojson(v)).join(", ")})`; },
  });
  function DBPointer(ns, id) { if (!new.target) return new DBPointer(ns, id); this.ns = ns; this.id = id; }
  give(DBPointer.prototype, {
    getCollection() { return this.ns; }, getId() { return this.id; }, fetch() { return db; }, toString() { return this.tojson(); },
    tojson() { return `DBPointer(${tojson(this.ns)}, ${tojson(this.id)})`; },
  });
  function Code(code, scope) { if (!new.target) return new Code(code, scope); this.code = code; if (scope !== undefined) this.scope = scope; }
  give(Code.prototype, { toString() { return `Code(${quoted(this.code)}${this.scope ? ", " + tojson(this.scope) : ""})`; } });

  // ---- as text ------------------------------------------------------------------------------------------

  const spelled = (v, unit, line, at) => {
    if (v === null) return "null";
    if (typeof v === "string") return quoted(v);
    if (typeof v !== "object" && typeof v !== "function") return String(v);
    if (typeof v.tojson === "function" && !isList(v)) return v.tojson(unit, line);
    if (typeof v === "function") return v.toString();
    const inner = at + unit, parts = [];
    if (isList(v)) {
      if (v.length === 0) return "[ ]";
      for (let i = 0; i < v.length; i++) parts.push(inner + spelled(v[i], unit, line, inner));
      return `[\n${parts.join(",\n")}\n${at}]`;
    }
    for (const name in v) if (v[name] !== anything[name]) parts.push(`${inner}${quoted(name)} : ${spelled(v[name], unit, line, inner)}`);
    return parts.length === 0 ? "{ }" : `{\n${parts.join(",\n")}\n${at}}`;
  };
  const inOneLine = (s) => s.replace(/[\t\r\n]+/g, " ");
  const tojson = (v, unit, line) => {
    const s = spelled(v, unit || "\t", line, "");
    return line === true || (line !== false && !unit && s.length < 80) ? inOneLine(s) : s;
  };
  const strict = (v) => {
    if (v !== null && typeof v === "object" && typeof v.toJSON === "function") v = v.toJSON();
    if (v === null || typeof v !== "object") return quoted(v) ?? "null";
    if (isList(v)) return v.length === 0 ? "[ ]" : `[ ${v.map(strict).join(", ")} ]`;
    const names = keysOf(v);
    return names.length === 0 ? "{ }" : `{ ${names.map((n) => `${quoted(n)} : ${strict(v[n])}`).join(", ")} }`;
  };

  // ---- order of values, as an index has it --------------------------------------------------------------------

  const rank = (v) => {
    if (v === null || v === undefined) return 2;
    switch (typeof v) {
      case "number": return 3;
      case "string": return 4;
      case "boolean": return 9;
      case "function": return v === MinKey ? 0 : v === MaxKey ? 99 : 13;
    }
    if (isList(v)) return 6;
    if (v instanceof Date) return 10;
    if (v instanceof RegExp) return 12;
    if (v instanceof Timestamp) return 11;
    return { 0x12: 3, 0x10: 3, 0x13: 3, 0x05: 7, 0x07: 8 }[type(v)] ?? 5;
  };
  const before = (a, b) => (a < b ? -1 : a > b ? 1 : 0);
  const ordered = (a, b, named) => {
    const k = rank(a), other = rank(b);
    if (k !== other) return before(k, other);
    switch (k) {
      case 3: return before(typeof a === "object" ? Number(text(a)) : a, typeof b === "object" ? Number(text(b)) : b);
      case 4: case 9: return before(a, b);
      case 10: return before(a.getTime(), b.getTime());
      case 7: return before(size(a), size(b)) || before(purpose(a), purpose(b)) || before(hex(a), hex(b));
      case 8: return before(hex(a), hex(b));
      case 11: return before(a.t, b.t) || before(a.i, b.i);
      case 12: case 13: return before(String(a), String(b));
      case 5: case 6: {
        const x = keysOf(a), y = keysOf(b);
        if (!named && k === 5) { x.sort(); y.sort(); }
        for (let i = 0; i < x.length && i < y.length; i++) {
          const c = before(rank(a[x[i]]), rank(b[y[i]])) || (k === 5 ? before(x[i], y[i]) : 0) || ordered(a[x[i]], b[y[i]], named);
          if (c) return c;
        }
        return before(x.length, y.length);
      }
      default: return 0;
    }
  };

  // ---- the functions that are there -------------------------------------------------------------------------------

  const ISODate = (s) => {
    if (s === undefined) return new Date();
    const at = /^(\d{4})-?(\d\d)-?(\d\d)(?:[T ](\d\d)(?::?(\d\d)(?::?(\d\d)(?:[.,](\d+))?)?)?)?(Z|([+-])(\d\d):?(\d\d)?)?$/.exec(s);
    if (!at) throw new Error("invalid ISO date: " + s);
    const n = (i) => (at[i] === undefined ? 0 : +at[i]), ms = at[7] === undefined ? 0 : Math.trunc(Number("0." + at[7]) * 1000);
    const time = Date.UTC(n(1), n(2) - 1, n(3), n(4), n(5), n(6), ms), date = new Date(time);
    if (n(1) < 100) date.setUTCFullYear(n(1));
    if (date.getUTCMonth() !== n(2) - 1 || date.getUTCDate() !== n(3) || n(4) > 23 || n(5) > 59 || n(6) > 59) throw new Error("invalid ISO date: " + s);
    const off = (n(10) * 60 + n(11)) * 60000;
    return new Date(date.getTime() - (at[9] === "-" ? -off : off));
  };
  const twice = (n) => String(n).padStart(2, "0");
  const failed = (text) => { throw new Error(text === undefined ? "assert failed" : typeof text === "function" ? text() : text); };
  const version = () => "8.3.3";

  give(all, {
    DBRef, DBPointer, Code, ISODate, tojson, tostrictjson: strict, version, sleep, hex_md5: md5,
    tojsononeline(v) { return tojson(v, "", true); }, tojsonObject(v, unit, line) { return line ? tojson(v, unit, line) : spelled(v, unit || "\t", line, ""); },
    toJsonForLog(v) { return quoted(v); }, print() {}, printjson() {}, printjsononeline() {}, gc() {}, getJSHeapLimitMB() { return 1100; },
    buildInfo() { return { version: version() }; },
    isNumber(v) { return typeof v === "number"; }, isString(v) { return typeof v === "string"; }, isObject(v) { return typeof v === "object"; },
    sortDoc(v) {
      if (isList(v)) return v.map(sortDoc);
      const isPlain = v !== null && typeof v === "object" && type(v) === undefined && !(v instanceof Date);
      return isPlain ? Object.fromEntries(keysOf(v).sort().map((n) => [n, sortDoc(v[n])])) : v;
    },
    bsonWoCompare(a, b) { return ordered(a, b, true); }, bsonBinaryEqual(a, b) { return ordered(a, b, true) === 0 && bsonsize(a) === bsonsize(b); },
    bsonUnorderedFieldsCompare(a, b) { return ordered(a, b, false); }, bsonObjToArray(v) { return keysOf(v).map((n) => v[n]); },
    formatErrorMsg(text) { return text; }, doassert: failed, assert(it, text) { if (!it) failed(text); }, __lastres__: {},
  });

  give(Object, {
    keySet: (o) => keysOf(o), bsonsize,
    extend(to, from, deep) {
      for (const name in from) {
        const v = from[name], isDeeper = deep && v !== null && typeof v === "object" && type(v) === undefined;
        to[name] = isDeeper ? Object.extend(typeof v.length === "number" ? [] : {}, v, true) : v;
      }
      return to;
    },
    merge(a, b, deep) { return Object.extend(Object.extend({}, a, deep), b, deep); },
    deepMerge(...all) {
      const to = {};
      for (const o of all) for (const n of keysOf(o)) {
        const v = o[n], isDeeper = v !== null && typeof v === "object" && !isList(v) && type(v) === undefined && typeof to[n] === "object";
        to[n] = isDeeper ? Object.deepMerge(to[n], v) : v;
      }
      return to;
    },
  });
  give(anything, { bsonsize() { return bsonsize(this); } });
  const ofLists = {
    contains(l, v) { return l.some((e) => e == v || (typeof e === "object" && typeof v === "object" && ordered(e, v, true) === 0)); },
    unique(l) { return l.filter((v, i) => l.findIndex((w) => ordered(v, w, true) === 0) === i); },
    shuffle(l) { for (let i = l.length - 1; i > 0; i--) { const k = Math.floor(Math.random() * (i + 1)); [l[i], l[k]] = [l[k], l[i]]; } return l; },
    sum(l) { return l.length === 0 ? null : l.reduce((a, b) => a + b); }, avg(l) { return l.length === 0 ? null : Array.sum(l) / l.length; },
    stdDev(l) { const middle = Array.avg(l); return Math.sqrt(Array.sum(l.map((v) => (v - middle) ** 2)) / l.length); },
    tojson(l, unit, line) { return line ? tojson(l, unit, line) : spelled(l, unit || "\t", line, ""); }, fetchRefs(l) { return l.map((r) => r.fetch()); },
  };
  for (const name of own(ofLists)) {
    const f = ofLists[name];
    const checked = (l, ...more) => { if (isList(l)) return f(l, ...more); throw new Error(`The first argument to Array.${name} must be an array`); };
    give(Array, { [name]: checked });
  }
  give(String.prototype, {
    pad(n, right, by) { return right ? this.padEnd(n, by) : this.padStart(n, by); }, ltrim() { return this.trimStart(); }, rtrim() { return this.trimEnd(); },
  });
  give(Number.prototype, { zeroPad(n) { return String(this).padStart(n, "0"); }, toPercentStr() { return (this * 100).toFixed(2) + "%"; } });
  give(Date, { timeFunc(f, times) { const from = Date.now(); for (let i = 0; i < (times || 1); i++) f(); return Date.now() - from; } });
  give(Date.prototype, {
    tojson() {
      if (Number.isNaN(this.getTime())) return "ISODate(\"0NaN-NaN-NaNTNaN:NaN:NaNZ\")";
      const ms = this.getUTCMilliseconds(), year = this.getUTCFullYear();
      const day = [String(year).padStart(4, "0"), twice(this.getUTCMonth() + 1), twice(this.getUTCDate())].join("-");
      const time = [this.getUTCHours(), this.getUTCMinutes(), this.getUTCSeconds()].map(twice).join(":");
      return `ISODate("${day}T${time}${ms ? "." + String(ms).padStart(3, "0") : ""}Z")`;
    },
  });
  give(RegExp.prototype, { tojson() { return this.toString(); }, toJSON() { return { $regex: this.source, $options: this.flags }; } });

  // Its keys are values as in documents, so two that look the same are one. It is another one than JavaScript's.
  function Map() { this._data = {}; }
  Object.assign(Map.prototype, {
    put(key, value) { const at = this._get(key), old = at.value; at.value = value; return old; },
    get(key) { return this._get(key).value; },
    _get(key) {
      const l = (this._data[Map.hash(key)] ??= []);
      let at = l.find((e) => ordered(key, e.key, true) === 0);
      if (!at) l.push((at = { key }));
      return at;
    },
    values() { return Object.values(this._data).flat(); },
  });
  Map.hash = (v) => (v === null || v === undefined ? String(v) : typeof v === "object" ? "a" + tojson(v, "", true) : v.toString());
  give(all, { Map });
})();
