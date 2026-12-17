#!/usr/bin/env bun
// Checks that diff-hl's indicator in the terminal sits next to the text: in the last column of
// the left margin, which olivetti widens to center the text, and at the far left without it.
// And that it spans the rows that a changed line wraps to, and those of an image.
// Run after `just tangle`.

import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";
import { Screen } from "./lib/screen";

requireCompiledInit();
await useCurrentBundle();
const repo = join(tmp, "repo");
mkdirSync(repo);
const file = join(repo, "notes.txt");
const changes: Record<number, string> = { 3: "changed line", 5: "word ".repeat(60).trim(), 7: "image" };
const text = (changed: boolean) => `${Array.from({ length: 10 }, (_, i) => (changed && changes[i]) || `line ${i}`).join("\n")}\n`;
writeFileSync(file, text(false));
for (const args of [["init", "-q"], ["add", "."], ["-c", "user.email=t@e", "-c", "user.name=t", "commit", "-qm", "init"]]) Bun.spawnSync(["git", ...args], { cwd: repo });
writeFileSync(file, text(true));

const server = join(tmp, "server");
const screen = new Screen((data) => proc.terminal?.write(data));
let parsed = Promise.resolve();
const proc = runInTerminal([...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, file], {
  cwd: repo,
  timeout: 90_000,
  onData: (chunk) => {
    const copy = chunk.slice();
    parsed = parsed.then(() => screen.write(copy));
  },
});
process.on("exit", () => proc.kill());
const evaluate = (form: string) =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
const hunks = `(with-current-buffer "notes.txt" (length (seq-filter (lambda (o) (overlay-get o 'diff-hl)) (overlays-in 1 (point-max)))))`;
for (let i = 0; i < 100 && ["", "0"].includes(evaluate(hunks)); i++) await Bun.sleep(200);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
// The column of the indicator on the changed line, and the width of the left margin
const where = async () => {
  await Bun.sleep(1000);
  await parsed;
  const line = screen.lines().find((l) => l.includes("changed line")) ?? "";
  const margin = Number(evaluate(`(or (car (window-margins (get-buffer-window "notes.txt"))) 0)`));
  const rows = (text: RegExp) => screen.lines().filter((l) => text.test(l)).map((l) => l.search(/\S/));
  return { column: line.search(/\S/), margin, line, wrapped: rows(/word/), image: rows(/row[abc]/), plain: rows(/line [0-24689]/) };
};

evaluate(`(with-current-buffer "notes.txt" (save-excursion (goto-char (point-min)) (search-forward "image") (overlay-put (make-overlay (match-beginning 0) (point)) 'display "rowa\\nrowb\\nrowc")))`);
type Where = Awaited<ReturnType<typeof where>>;
const spans = (name: string, at: Where) => {
  const column = Math.max(at.margin - 1, 0);
  check(`${name}, it spans the rows of a wrapped line`, at.wrapped.length > 1 && at.wrapped.every((c) => c === column), JSON.stringify(at));
  check(`${name}, it spans the rows of an image`, at.image.length === 3 && at.image.every((c) => c === column), JSON.stringify(at));
  check(`${name}, unchanged lines have none`, at.plain.length > 0 && at.plain.every((c) => c > column), JSON.stringify(at));
};
const plain = await where();
spans("without olivetti", plain);
check("without olivetti, the indicator is at the far left", plain.column === 0, JSON.stringify(plain));
evaluate(`(with-current-buffer "notes.txt" (setq-local olivetti-body-width 40) (olivetti-mode 1))`);
const centered = await where();
spans("with olivetti", centered);
check("with olivetti, the indicator is in the last column of the margin", centered.margin > 1 && centered.column === centered.margin - 1, JSON.stringify(centered));
evaluate(`(with-current-buffer "notes.txt" (setq-local olivetti-body-width 60) (olivetti-set-window (get-buffer-window)))`);
const narrower = await where();
check("when olivetti changes the margin, the indicator follows", narrower.margin !== centered.margin && narrower.column === narrower.margin - 1, JSON.stringify(narrower));
evaluate(`(with-current-buffer "notes.txt" (olivetti-mode -1))`);
const off = await where();
check("turning olivetti off puts the indicator back at the far left", off.column === 0, JSON.stringify(off));
report(lines);
