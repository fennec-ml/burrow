// What `npm pack` makes, installed into an empty project and used from there. With the word "registry" the project also gets
// TypeScript, a bundler and the `bson` package, for which it needs the network.

import { execFileSync } from "node:child_process";
import { copyFileSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";
import { gzipSync } from "node:zlib";
import { equal, ok, same, test } from "./check.mjs";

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
  for (const [name, most] of [["engine.js", 215_000], ["lite/engine.js", 84_000]]) {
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

await test("the first example of the README, as JavaScript and as TypeScript", () => {
  const [, example] = readFileSync(beside("../../npm/README.md"), "utf8").match(/```js\n([^]*?)```/);
  for (const name of process.features.typescript ? ["example.js", "example.ts"] : ["example.js"]) {
    file(name, example);
    equal(run("node", name), "[]\n[ 'Ada', 'Grace' ]\n[ 'Ada', 'Grace', 'Tim' ]\n");
  }
});

if (process.argv[2] === "registry") {
  // the oldest and the newest that it is for
  install("typescript@latest", "oldest@npm:typescript@5.0", "bson@latest", "esbuild@latest");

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

  await test("a bundler leaves out what is not used", () => {
    file("unused.js", 'import * as burrow from "@fennec-ml/burrow";\nimport { Collection } from "@fennec-ml/burrow/lite";\n');
    equal(run("node_modules/.bin/esbuild", "unused.js", "--bundle", "--format=esm").replace(/\/\/.*|\s/g, ""), "");
  });
}
