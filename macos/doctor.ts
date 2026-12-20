// Lists the code-sign clones that apps like Chrome and Zoom leave in the user's X folder when they do not quit cleanly.
// With --fix, deletes the ones no process holds open.
import { $ } from "bun";
import { readdirSync, rmSync, statSync } from "node:fs";
import { basename, join } from "node:path";

const fix = process.argv.includes("--fix");
const x = join((await $`getconf DARWIN_USER_TEMP_DIR`.text()).trim(), "../X");
const open = await $`lsof -Fn +D ${x}`.nothrow().quiet().text();

const clones = readdirSync(x)
  .filter((d) => d.endsWith(".code_sign_clone"))
  .flatMap((d) => readdirSync(join(x, d)).map((c) => join(x, d, c)));

const stale: string[] = [];
for (const clone of clones) {
  const live = open.includes(`/${basename(clone)}/`);
  if (!live) stale.push(clone);
  const size = (await $`du -sh ${clone}`.text()).split("\t")[0];
  const date = statSync(clone).mtime.toLocaleString("sv-SE").slice(0, 16);
  console.log(`${live ? "live " : "stale"} ${size.padStart(5)}  ${date}  ${clone}`);
}

// du counts the blocks a clone still shares with the installed app, so deleting frees less than it shows
console.log(`${stale.length} stale code-sign clone(s)`);
if (fix) {
  for (const clone of stale) rmSync(clone, { recursive: true, force: true });
  if (stale.length) console.log(`deleted ${stale.length}`);
}
