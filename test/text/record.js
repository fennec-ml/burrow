// Asks a real mongod what it makes of each word in words.txt and of each search in searches.txt, and writes its answers below them. Run by record.sh.
const fs = require("fs");
const t = db.getSiblingDB("text");
t.dropDatabase();
t.c.insertOne({ a: "x" });
t.c.createIndex({ a: "text" });

const parsed = (text) => {
  let { winningPlan: plan } = t.runCommand({ explain: { find: "c", filter: { $text: text } }, verbosity: "queryPlanner" }).queryPlanner;
  return plan.parsedTextQuery || { terms: [], negatedTerms: [], phrases: [], negatedPhrases: [] };
};

const answers = {
  words: (line) => {
    const [language, words] = line.split(": ");
    return words.split(" ").map((word) => parsed({ $search: word, $language: language }).terms[0] ?? "-").join(" ");
  },
  searches: (line) => JSON.stringify(parsed(JSON.parse(line))),
};

for (const [name, answer] of Object.entries(answers)) {
  const lines = fs.readFileSync(name + ".txt", "utf8").split("\n").filter((line) => !line.startsWith("=> "));
  fs.writeFileSync(name + ".txt", lines.map((line) => (line === "" || line.startsWith("#") ? line : line + "\n=> " + answer(line))).join("\n"));
}
