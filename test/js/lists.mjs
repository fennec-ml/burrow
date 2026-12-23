// The live lists of the README in React, Svelte and Vue: what they show at first, and after a write. package.mjs has put the examples beside this file.

import { build } from "esbuild";
import { Window } from "happy-dom";
import { readFileSync, writeFileSync } from "node:fs";
import { compile } from "svelte/compiler";
import { people } from "./people.js";

const window = new Window();
globalThis.window = window;
for (const name of ["document", "Element", "HTMLElement", "Node", "Text", "Comment"]) globalThis[name] = window[name];
globalThis.IS_REACT_ACT_ENVIRONMENT = true;

const begin = () => {
  people.remove({});
  people.insertMany([{ name: "Grace", age: 85 }, { name: "Ada", age: 36 }, { name: "Tim", age: 17 }]);
};
const birthday = () => {
  people.updateOne({ name: "Tim" }, { $inc: { age: 1 } });
};
// all of them have the same people
const built = async (from, options) => {
  await build({ entryPoints: [from], outfile: `${from}.mjs`, bundle: true, format: "esm", platform: "node", external: ["./people.js"], logLevel: "error", ...options });
  return import(`./${from}.mjs`);
};

{
  console.log("react");
  const { Adults } = await built("react.jsx", { jsx: "automatic", packages: "external" });
  const { act, createElement } = await import("react");
  const { createRoot } = await import("react-dom/client");
  const { renderToString } = await import("react-dom/server");
  const page = document.createElement("div");
  const root = createRoot(page);
  begin();
  await act(() => root.render(createElement(Adults)));
  console.log(page.textContent);
  await act(birthday);
  console.log(page.textContent);
  console.log("on a server:", renderToString(createElement(Adults)).replace(/<[^>]*>/g, ""));
  await act(() => root.unmount());
}

{
  console.log("svelte");
  writeFileSync("adults.js", compile(readFileSync("adults.svelte", "utf8"), { generate: "client", filename: "adults.svelte" }).js.code);
  writeFileSync("svelte.js", 'export { default as Adults } from "./adults.js"; export { flushSync, mount, unmount } from "svelte";');
  const { Adults, flushSync, mount, unmount } = await built("svelte.js", { conditions: ["browser"] });
  const page = document.createElement("div");
  begin();
  const mounted = mount(Adults, { target: page });
  flushSync();
  console.log(page.textContent);
  birthday();
  flushSync();
  console.log(page.textContent);
  await unmount(mounted);
}

{
  console.log("vue");
  const { effectScope } = await import("vue");
  const { adults } = await import("./vue.js");
  const scope = effectScope();
  begin();
  const list = scope.run(adults);
  const shown = () => list.value.map((person) => person.name).join("");
  console.log(shown());
  birthday();
  console.log(shown());
  scope.stop();
}
