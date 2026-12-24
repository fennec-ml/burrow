// What a function of a query finds beside JavaScript's own things: the values of BSON, and the helpers that MongoDB has. Written from what a mongod answers,
// and from nothing else.
(function () {
  "use strict";
  const { text, number, upper, lower, hex, purpose, size, type, digits, bsonsize, md5, sleep, refuse, valueOf, kinds } = globalThis.native;
  delete globalThis.native;
  // what a mongod has not got either
  const others = ["Reflect", "Atomics", "SharedArrayBuffer", "DisposableStack", "AsyncDisposableStack", "SuppressedError", "queueMicrotask"];
  for (const name of others) delete globalThis[name];
  const [long, int, decimal, id, bytes, stamp, least, greatest, reference, ordinary, source, place] = kinds;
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

  function DBRef(...given) {
    const [ref, id, db] = given;
    if (given.length !== 2 && given.length !== 3) refuse(2, "DBRef needs 2 or 3 arguments");
    if (typeof ref !== "string") refuse(2, "DBRef 1st parameter must be a string");
    if (given.length === 3 && typeof db !== "string") refuse(2, "DBRef 3rd parameter must be a string");
    const it = new.target ? this : Object.create(reference);
    it.$ref = ref;
    it.$id = id;
    if (db) it.$db = db;
    return it;
  }
  DBRef.prototype = kind(reference, "DBRef", {
    constructor: DBRef, getRef() { return this.$ref; }, getId() { return this.$id; }, getDb() { return this.$db; }, getCollection() { return this.$ref; },
    fetch() { return db; }, toString() { return this.tojson(); },
    tojson() { return `DBRef(${[this.$ref, this.$id, this.$db].filter((v) => v !== undefined).map((v) => tojson(v)).join(", ")})`; },
  });
  kind(place, "DBPointer", {
    getCollection() { return this.ns; }, getId() { return this.id; }, fetch() { return db; }, toString() { return this.tojson(); },
    tojson() { return `DBPointer(${tojson(this.ns)}, ${tojson(this.id)})`; },
  });
  // the scope as a mongod shows documents in its messages
  const shown = (v) => {
    if (typeof v === "number") return Number.isInteger(v) && Math.abs(v) < 1e16 ? (Object.is(v, -0) ? "-0.0" : v.toFixed(1)) : digits(v);
    if (typeof v === "string") return `"${v}"`;
    if (v === null || typeof v !== "object" || v instanceof RegExp) return String(v);
    if (v instanceof Date) return `new Date(${v.getTime()})`;
    if (type(v) !== undefined) return type(v) === 0x07 ? `ObjectId('${hex(v)}')` : type(v) === 0x05 ? spelledBytes(v) : text(v);
    if (isList(v)) return v.length === 0 ? "[]" : `[ ${v.map(shown).join(", ")} ]`;
    return ofScope(v);
  };
  const ofScope = (v) => {
    const names = v === null || typeof v !== "object" ? [] : keysOf(v);
    return names.length === 0 ? "{}" : `{ ${names.map((name) => `${name}: ${shown(v[name])}`).join(", ")} }`;
  };
  kind(source, "Code", { toString() { return `Code({"code":"${this.code}","scope":${ofScope(this.scope)}"})`; } });

  // ---- as text ------------------------------------------------------------------------------------------

  // What is within more than a hundred others is not looked at. With a [line] there is no other, whatever the unit is.
  const spelled = (v, unit, line, depth, sorted) => {
    switch (typeof v) {
      case "string": return quoted(v);
      case "symbol": case "bigint": throw new Error(`tojson can't handle type ${typeof v}`);
      case "function": return v === MinKey || v === MaxKey ? v.tojson() : String(v);
      case "object": break;
      default: return String(v);
    }
    if (v === null) return "null";
    if (typeof v.tojson === "function") return v.tojson(unit, line, depth, sorted);
    if (v instanceof Error) return `new ${v.name}(${quoted(v.message)})`;
    if (v instanceof Set) return `new Set(${spelled([...v], unit, line, depth, sorted)})`;
    if (depth > 100 || typeof v.toString !== "function") return isList(v) ? "[Array]" : "[Object]";
    const next = line ? "" : unit || "\t", inner = next.repeat(depth + 1), parts = [];
    if (isList(v)) for (let i = 0; i < v.length; i++) parts.push(inner + spelled(v[i], next, line, depth + 1, sorted));
    else for (const name of namesOf(v, sorted)) {
      const field = v[name];
      if (field !== null && field !== undefined) parts.push(`${inner}"${name}" : ${spelled(field, next, line, depth + 1, sorted)}`);
    }
    const [open, close] = isList(v) ? "[]" : "{}";
    if (parts.length === 0) return `${open} ${close}`;
    return line ? `${open} ${parts.join(", ")} ${close}` : `${open}\n${parts.join(",\n")}\n${next.repeat(depth)}${close}`;
  };
  // also those that it has from others
  const namesOf = (v, sorted) => { const all = []; for (const name in v) all.push(name); return sorted ? all.sort() : all; };
  const tojson = (v, unit, line, depth = 0, sorted = false) => {
    const s = spelled(v, unit || "", line, depth, sorted), isShort = (line ?? true) == true && !unit && s.length < 80;
    return isShort && typeof v === "object" ? s.replace(/[\t\r\n]+/g, " ") : s;
  };

  // MongoDB's older form of JSON, of what a document would be
  const twice = (n) => String(n).padStart(2, "0");
  const strictDate = (v) => {
    const date = Number.isNaN(v.getTime()) ? new Date(0) : v, ms = date.getTime(), off = -date.getTimezoneOffset();
    if (ms < 0 || date.getFullYear() > 9999) return `{ "$date" : { "$numberLong" : "${ms}" } }`;
    const zone = `${off < 0 ? "-" : "+"}${twice(Math.trunc(Math.abs(off) / 60))}:${twice(Math.abs(off) % 60)}`;
    return `{ "$date" : "${new Date(ms + off * 60000).toISOString().slice(0, -1)}${zone}" }`;
  };
  const isValue = (v) => type(v) !== undefined || [Date, RegExp, Timestamp, Code, DBPointer].some((of) => v instanceof of);
  const strict = (v, isPretty, depth) => {
    switch (typeof v) {
      case "number": return Number.isFinite(v) ? digits(v) : String(v);
      case "string": return quoted(v.toWellFormed());
      case "undefined": return "{ \"$undefined\" : true }";
      case "function": return v === MinKey || v === MaxKey ? v.tojson() : `{ "$code" : ${quoted(String(v))} }`;
      case "object": break;
      default: return String(v);
    }
    if (v === null) return "null";
    if (v instanceof Date) return strictDate(v);
    if (v instanceof DBPointer) return `{ "$ref" : ${quoted(String(v.ns))}, "$id" : "${hex(v.id)}" }`;
    if (v instanceof Code) {
      const has = v.scope !== null && typeof v.scope === "object" && !isList(v.scope) && !isValue(v.scope) && keysOf(v.scope).length > 0;
      return `{ "$code" : ${quoted(v.code)}${has ? `, "$scope" : ${strict(v.scope, false, 0)}` : ""} }`;
    }
    if (isValue(v)) return strict(v.toJSON(), false, 0);
    // a list is only one where it is in something else
    const isOne = isList(v) && depth > 0, space = isPretty ? " " : "";
    const parts = isOne ? Array.from(v, (e) => strict(e, isPretty, depth + 1))
      : keysOf(v).map((name) => `${quoted(name.toWellFormed())} : ${space}${strict(v[name], isPretty, depth + 1)}`);
    const [open, close] = isOne ? "[]" : "{}", at = `\n${"    ".repeat(depth)}`;
    if (parts.length === 0) return open + close;
    return isPretty ? `${open}${parts.map((part) => `${at}     ${part}`).join(",")} ${at}${close}` : `${open} ${parts.join(", ")} ${close}`;
  };

  // what JSON leaves out or does not know, and an object within itself
  const forLog = (v) => {
    const above = [];
    return quoted(v, function (name, value) {
      const was = this[name];
      while (above.length > 0 && above[above.length - 1] !== this) above.pop();
      if (was === undefined) return { $undefined: true };
      if (was instanceof Date) return { $date: was.toISOString().replace("Z", "+00:00") };
      if (was instanceof Error) return { $error: was.message };
      if (was instanceof Set) value = { $set: [...was] };
      if (value === null || typeof value !== "object") return value;
      if (above.includes(value)) return "[recursive]";
      above.push(value);
      return value;
    });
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

  // Nobody asks whether there is such a month or hour: a thirteenth month is the first one of the next year.
  function ISODate(s) {
    if (!s) return new Date();
    const at = /^(\d{4})-?(\d\d)-?(\d\d)(?:[T ](\d\d)(?::?(\d\d)(?::?(\d\d)(?:\.(\d+))?)?)?(?:Z|([+-])(\d\d):?(\d\d)?)?)?$/.exec(s);
    if (!at) throw new Error("invalid ISO date: " + s);
    const n = (i) => (at[i] === undefined ? 0 : +at[i]), date = new Date(0), off = (n(9) * 60 + n(10)) * (at[8] === "-" ? -1 : 1);
    date.setUTCFullYear(n(1), n(2) - 1, n(3));
    date.setUTCHours(n(4), n(5) - off, n(6), at[7] === undefined ? 0 : Math.round(Number("0." + at[7]) * 1000));
    return date;
  }
  const failed = (text) => { throw new Error(text === undefined ? "assert failed" : typeof text === "function" ? text() : text); };
  const version = () => "8.3.3";

  give(all, {
    DBRef, ISODate, tojson, version, sleep, hex_md5: md5, tojsononeline(v) { return tojson(v, " ", true); },
    tojsonObject(v, unit, line, depth = 0, sorted = false) { return spelled(v, unit, line, depth, sorted); },
    tostrictjson(v, ...more) {
      const isOne = v !== null && typeof v === "object" && !isValue(v), [isPretty] = more;
      if (!isOne || more.length > 1 || (more.length === 1 && typeof isPretty !== "boolean")) refuse(40275, "tostrictjson takes a single BSON object " +
        "argument, and on optional boolean argument for prettyPrint -- tostrictjson(obj, prettyPrint = false)");
      bsonsize(v); // which refuses what no document can have
      return strict(v, isPretty === true, 0);
    },
    toJsonForLog(v) { return forLog(v); }, print() {}, printjson() {}, printjsononeline() {}, gc() {}, getJSHeapLimitMB() { return 1100; },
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
    tojson(l, unit, line, depth = 0, sorted = false) { return spelled(l, unit, line, depth, sorted); }, fetchRefs(l) { return l.map((r) => r.fetch()); },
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
      return `ISODate("${this.toISOString().replace(".000Z", "Z")}")`;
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
