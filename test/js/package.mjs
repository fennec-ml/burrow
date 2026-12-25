// What `npm pack` makes, installed into an empty project and used from there. With the word "registry" the project also gets
// TypeScript, a bundler, React, Svelte, Vue and the `bson` package, for which it needs the network.

import { execFileSync, spawnSync } from "node:child_process";
import { copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { gzipSync } from "node:zlib";
import { equal, fail, match, ok, same, test } from "./check.mjs";

const beside = (path) => fileURLToPath(new URL(path, import.meta.url));
const project = mkdtempSync(join(tmpdir(), "burrow-npm-"));
process.on("exit", () => rmSync(project, { recursive: true }));

const run = (command, ...args) =>
  execFileSync(command, args, { cwd: project, encoding: "utf8", env: { ...process.env, npm_config_cache: join(project, "cache"), npm_config_update_notifier: "false" } });
const install = (...packages) => run("npm", "install", "--no-audit", "--no-fund", "--loglevel=error", ...packages);
const file = (name, text) => writeFileSync(join(project, name), text);

const [packed] = Object.values(JSON.parse(run("npm", "pack", beside("../../npm"), "--json", "--pack-destination", project)));

await test("the files of the package", () => {
  const modules = ["collection", "cursor", "database", "ejson", "engine", "functions", "index", "transaction", "values"].map((name) => `${name}.js`);
  const edition = [...modules, "index.d.ts"];
  same(packed.files.map((f) => f.path).sort(), ["LICENSE", "NOTICES", "README.md", "package.json", ...edition, ...edition.map((name) => `lite/${name}`)].sort());
});

// What a page has to load. More than this is a mistake or worth a thought.
await test("the size", () => {
  for (const [name, most] of [["engine.js", 216_000], ["lite/engine.js", 81_700]]) {
    const size = gzipSync(readFileSync(beside(`../../npm/${name}`)), { level: 9 }).length;
    ok(size <= most, `${name} has ${size} bytes when compressed, and should have at most ${most}`);
  }
});

await test("a page may forbid what would run text as a program", () => {
  const engine = readFileSync(beside("../../npm/engine.js"), "utf8");
  same(engine.match(/\beval\(|\bnew\s+Function\b|\brequire\(|\bprocess\b\s*\./g), null);
});

file("package.json", '{ "type": "module", "private": true }');
install("--offline", packed.filename);

await test("what one sees of an error that nobody catches", () => {
  file("uncaught.js", 'import { Collection } from "@fennec-ml/burrow";\nconst c = new Collection();\nc.insert({ _id: 1 });\nc.insert({ _id: 1 });\n');
  const { status, stderr } = spawnSync("node", ["uncaught.js"], { cwd: project, encoding: "utf8" });
  equal(status, 1);
  match(stderr, /^file:\S+values\.js:\d+\n.*throw new MongoError.*\n *\^\s+MongoError: E11000 [^]*uncaught\.js:4:3/);
});

// An example of the README, by something that is in it.
const readme = readFileSync(beside("../../npm/README.md"), "utf8");
const example = (part) =>
  [...readme.matchAll(/```\w+\n([^]*?)```/g)].map(([, text]) => text).find((text) => text.includes(part)) ?? fail(`the README has no example with ${part}`);

await test("the first example of the README, as JavaScript and as TypeScript", () => {
  for (const name of process.features.typescript ? ["example.js", "example.ts"] : ["example.js"]) {
    file(name, example("people.insertMany"));
    equal(run("node", name), "[]\n[ 'Ada', 'Grace' ]\n[ 'Ada', 'Grace', 'Tim' ]\n");
  }
});

await test("its examples for several collections, for what is kept, for plain objects and of the lite edition", () => {
  file("several.js", `${example("new Database").replace("books.aggregate", "const [book] = $&")}\nconsole.log(book.title, "by", book.by[0].name);`);
  equal(run("node", "several.js"), "The Dispossessed by Ursula\n");

  file("page.js", `import { Collection } from "@fennec-ml/burrow";\nconst people = new Collection();\n${example("localStorage")}\nexport { people };`);
  file("kept.js", `
    const kept = new Map();
    Object.defineProperty(globalThis, "localStorage", { value: { getItem: (name) => kept.get(name) ?? null, setItem: (name, text) => kept.set(name, text) } });
    const { people } = await import("./page.js?first");
    people.insertOne({ name: "Ada", born: new Date("1815-12-10") });
    const { people: later } = await import("./page.js?second");
    console.log(later.find().map((p) => p.name + " " + p.born.getFullYear()));
  `);
  equal(run("node", "kept.js"), "[ 'Ada 1815' ]\n");

  const products = [{ tags: ["new", "red"], price: 10, stock: { count: 2 } }, { tags: ["new"], price: 5, stock: { count: 0 } }];
  const [first, , ...lines] = example("applyUpdate(").split("\n");
  const asked = lines.filter(Boolean).map((line) => `console.log(JSON.stringify(${line.replace(/;[^;]*$/, "")}));`);
  file("plain.js", `${first}\nconst products = ${JSON.stringify(products)}, [product] = products;\n${asked.join("\n")}`);
  same(run("node", "plain.js").trim().split("\n").map((line) => JSON.parse(line)), [
    true,
    [products[0]],
    [products[1], products[0]],
    { ...products[0], tags: ["new", "red", "sale"], price: 8 },
    [{ _id: "new", count: 2 }, { _id: "red", count: 1 }],
    { price: 10 },
    [products[1], products[0]],
    [null, 2, 10, "ten"],
  ]);

  file("lite.js", `${example("burrow/lite")}\nconsole.log(new Collection().find().count());`);
  equal(run("node", "lite.js"), "0\n");
});

if (process.argv[2] === "registry") {
  // the oldest and the newest that it is for
  install(...["typescript", "bson", "esbuild", "react", "react-dom", "svelte", "vue", "happy-dom"].map((name) => `${name}@latest`), "oldest@npm:typescript@5.0");

  await test("its types", () => {
    copyFileSync(beside("types.ts"), join(project, "types.ts"));
    const options = { strict: true, noUncheckedIndexedAccess: true, target: "es2022", module: "esnext", moduleResolution: "bundler", noEmit: true, types: [], lib: ["es2022", "dom"] };
    file("tsconfig.json", JSON.stringify({ compilerOptions: options, files: ["types.ts", "example.ts"] }));
    for (const compiler of ["typescript", "oldest"]) run("node", `node_modules/${compiler}/bin/tsc`);
  });

  await test("the classes of the bson package", () => {
    copyFileSync(beside("bson.mjs"), join(project, "bson.mjs"));
    equal(run("node", "bson.mjs"), "");
  });

  // each shows the list, and what a write makes of it
  await test("the live lists of the README, in React, Svelte and Vue", () => {
    copyFileSync(beside("lists.mjs"), join(project, "lists.mjs"));
    file("people.js", 'import { Collection } from "@fennec-ml/burrow";\nexport const people = new Collection("people");\n');
    file("react.jsx", `import { people } from "./people.js";\n${example("useSyncExternalStore")}\nexport { Adults };`);
    file("adults.svelte", example("<script>"));
    file("vue.js", `import { onScopeDispose, shallowRef } from "vue";\nimport { people } from "./people.js";\nexport const adults = () => {\n${example("shallowRef")}\nreturn adults;\n};`);
    const lines = "AdaGrace\nAdaGraceTim\n";
    equal(run("node", "lists.mjs"), `react\n${lines}on a server: AdaGraceTim\nsvelte\n${lines}vue\n${lines}`);
  });

  await test("a bundler leaves out what is not used", () => {
    file("unused.js", 'import * as burrow from "@fennec-ml/burrow";\nimport { Collection } from "@fennec-ml/burrow/lite";\n');
    equal(run("node_modules/.bin/esbuild", "unused.js", "--bundle", "--format=esm").replace(/\/\/.*|\s/g, ""), "");
  });
}
