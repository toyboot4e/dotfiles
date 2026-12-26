// Makes Hex's vocabulary match vocabulary.txt, printing each term it removes or changes.
import { $ } from "bun";
import { join } from "node:path";

type Entry = { term: string; sounds_like: string[] };

const text = await Bun.file(join(import.meta.dir, "vocabulary.txt")).text();
const wanted = new Map<string, string[]>();
for (const line of text.split("\n")) {
  if (/^\s*(#|$)/.test(line)) continue;
  const colon = line.indexOf(":");
  const term = line.slice(0, colon).trim();
  if (colon < 0 || !term) throw new Error(`not "<term>: <sounds-like>, ...": ${line}`);
  if (wanted.has(term)) throw new Error(`listed twice: ${term}`);
  wanted.set(term, line.slice(colon + 1).split(",").map((s) => s.trim()).filter(Boolean));
}
if (!wanted.size) throw new Error("vocabulary.txt has no terms");

const { entries }: { entries: Entry[] } = await $`hex vocabulary list --json`.json();
const current = new Map(entries.map((e) => [e.term, e.sounds_like]));
const describe = (term: string, spellings: string[]) => `${term}: ${spellings.join(", ")}`;
const lacks = (a: string[], b: string[]) => {
  const known = new Set(b.map((s) => s.toLowerCase()));
  return a.some((s) => !known.has(s.toLowerCase()));
};

for (const [term, spellings] of current) {
  if (wanted.has(term)) continue;
  await $`hex vocabulary remove ${term}`.quiet();
  console.log(`removed ${describe(term, spellings)}`);
}
for (const [term, spellings] of wanted) {
  const old = current.get(term);
  // Hex drops a spelling that differs from the term only in case
  const useful = spellings.filter((s) => s.toLowerCase() !== term.toLowerCase());
  if (old && !lacks(old, useful) && !lacks(useful, old)) continue;
  // `add` cannot take a spelling away
  if (old && lacks(old, useful)) await $`hex vocabulary remove ${term}`.quiet();
  await $`hex vocabulary add ${term} --sounds-like ${spellings.join(",")}`.quiet();
  console.log(`${old ? `changed ${describe(term, old)} ->` : "added"} ${describe(term, spellings)}`);
}
