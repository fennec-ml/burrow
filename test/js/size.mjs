// size.mjs FILE MOST: a page that loads this waits for all of it
import { statSync } from "node:fs";

const [file, most] = process.argv.slice(2);
const { size } = statSync(file);
if (size > Number(most)) {
  console.error(`${file} has ${size} bytes, and should have at most ${most}`);
  process.exit(1);
}
