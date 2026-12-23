// Asks a mongod what a text index of version 3 makes of every letter there is, and writes lib/text/letter_tables.ml.
//
//   mongosh --quiet --port 27017 test/text/letters.js > lib/text/letter_tables.ml        (some minutes)
//
// The question is a $search that has every letter between two others, k65zAz k66zBz ..., and explain shows the words it was cut into. What
// becomes of the letters that separate words shows only in a phrase, so there the question is which documents have it.
const t = db.getSiblingDB("letters");
t.dropDatabase();
t.none.insertOne({ a: "x" });
t.none.createIndex({ a: "text" }, { default_language: "none" });

const words = (search, options) => {
  const { queryPlanner } = t.runCommand({ explain: { find: "none", filter: { $text: { $search: search, ...options } } }, verbosity: "queryPlanner" });
  return queryPlanner.winningPlan.parsedTextQuery.terms;
};

// What every letter becomes that does not stay itself: null if it separates words, -1 if nothing is left of it.
const letters = (options) => {
  const changed = new Map();
  for (let from = 1; from < 0x110000; from += 800) {
    const codes = Array.from({ length: 800 }, (_, i) => from + i).filter((c) => c < 0x110000 && c !== 0x22 && !(c >= 0xd800 && c < 0xe000));
    if (!codes.length) continue;
    for (const word of words(codes.map((c) => `k${c}z${String.fromCodePoint(c)}z`).join(" "), options)) {
      const [, code, rest] = /^(?:k(\d+)z)?([^]*)$/u.exec(word);
      if (code === undefined) continue;
      const became = rest === "" ? null : rest === "z" ? -1 : rest.codePointAt(0);
      if (became !== +code) changed.set(+code, became);
    }
  }
  return changed;
};

// The separators x that the phrase "axb" is found in, of documents that have one of them there.
const inPhrase = (between) => t.separators.find({ $text: { $search: `z "a${between}b"` } }, { _id: 1 }).toArray().map(({ _id }) => _id);

const small = letters({ $diacriticSensitive: true });
const plain = letters({ $caseSensitive: true });
const folded = new Map([...plain].filter(([, became]) => became !== null));
for (const [code, became] of plain) if (became === null) t.separators.insertOne({ _id: code, a: `z a${String.fromCodePoint(code)}b` });
t.separators.createIndex({ a: "text" }, { default_language: "none" });
for (const code of inPhrase("")) folded.set(code, -1);
for (const [code, became] of plain) {
  const base = String.fromCodePoint(code).normalize("NFD").codePointAt(0);
  if (became === null && base !== code && inPhrase(String.fromCodePoint(base)).includes(code)) folded.set(code, base);
}

const ofKind = (map, kind) => [...map].filter(([, became]) => became === kind).map(([code]) => code).sort((a, b) => a - b);
const changes = (map) => [...map].filter(([, became]) => became !== null && became !== -1).sort(([a], [b]) => a - b);

// Neither has a kind of its own: a quotation mark, which no $search can ask for, separates; nothing is left of U+FEFF, whatever the options.
const separators = [0x22, ...ofKind(plain, null)].sort((a, b) => a - b);
const marks = ofKind(folded, -1).filter((code) => code !== 0xfeff);

const hex = (code) => "0x" + code.toString(16);
const filled = (items, indent, last) => {
  const lines = [indent];
  for (const item of items) {
    if (lines.at(-1).length + item.length > 156) lines.push(indent);
    lines[lines.length - 1] += (lines.at(-1) === indent ? "" : last === '"' ? "" : " ") + item;
  }
  return lines;
};

const ranges = (codes) => {
  const found = [];
  for (const code of codes) if (found.length && found.at(-1)[1] === code - 1) found.at(-1)[1] = code; else found.push([code, code]);
  return found.map(([first, last]) => `(${hex(first)}, ${hex(last)});`);
};

const capitals = () => {
  const found = [];
  for (const [code, became] of changes(small)) {
    const run = found.at(-1);
    if (run && run.behind === became - code && (code - run.last === run.step || (run.first === run.last && code - run.last <= 2))) {
      run.step = code - run.last;
      run.last = code;
    } else found.push({ first: code, last: code, step: 1, behind: became - code });
  }
  return found.map(({ first, last, step, behind }) => `(${hex(first)}, ${hex(last)}, ${step}, ${behind < 0 ? `(${behind})` : behind});`);
};

// Some letters are written as others when a text is normalized; an editor must not do that here.
const letter = (code) => { const c = String.fromCodePoint(code); return c.normalize("NFC") === c ? c : `\\u{${code.toString(16)}}`; };
const isIdeograph = (code) => code >= 0xf900 && code <= 0xfaff || code >= 0x2f800 && code <= 0x2fa1f;

const accented = () => {
  const groups = new Map();
  for (const [code, base] of changes(folded)) if (!isIdeograph(code)) groups.set(base, (groups.get(base) || "") + letter(code));
  return [...groups].sort(([a], [b]) => a - b).map(([base, variants], i) => (i ? " " : "") + letter(base) + variants);
};

const ideographs = () => {
  const runs = [];
  for (const [code, base] of changes(folded)) {
    if (!isIdeograph(code)) continue;
    if (runs.length && runs.at(-1).first + runs.at(-1).bases.length === code) runs.at(-1).bases.push(letter(base));
    else runs.push({ first: code, bases: [letter(base)] });
  }
  return runs.flatMap(({ first, bases }) => bases.length < 60 ? [`    (${hex(first)}, "${bases.join("")}");`] : [`    (${hex(first)},`, ...text(bases, 6).slice(0, -1), text(bases, 6).at(-1) + ");"]);
};
const text = (items, indent) => { const lines = filled(items, "", '"'); return lines.map((l, i) => " ".repeat(indent + (i ? 1 : 0)) + (i ? (l.startsWith(" ") ? "\\" : "") : '"') + l + (i === lines.length - 1 ? '"' : "\\")); };

print(`(* What a text index of version 3 makes of every letter. Made by test/text/letters.js from the answers of a mongod ${db.version()}. *)

(* The first and the last of the letters in a row that separate words. *)
let separators =
  [
${filled(ranges(separators), "    ").join("\n")}
  ]

(* The first and the last of the letters in a row of which nothing is left when diacritics do not count. *)
let marks =
  [
${filled(ranges(marks), "    ").join("\n")}
  ]

(* The first and the last of the capitals that follow each other in steps of so many, and how far behind them their small letters are. *)
let capitals =
  [
${filled(capitals(), "    ").join("\n")}
  ]

(* Each letter with those that become it when diacritics do not count. *)
let accented =
${text(accented(), 2).join("\n")}

(* The ideographs that others from here on, one after the other, stand for. *)
let ideographs =
  [
${ideographs().join("\n")}
  ]`);
t.dropDatabase();
