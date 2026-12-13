#!/usr/bin/env bun
// Benchmarks how soon a terminal Emacs draws its first frame: the median of EMACS_BENCH_RUNS
// starts (default 10) per start, in seconds from spawning it to the end of init, to the end
// of `window-setup-hook' and to a marker in the opened buffer reaching the terminal. Run after
// `just tangle`.

import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, median, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { momentsEnv, readMoments } from "./lib/moments";

const runs = Number(process.env.EMACS_BENCH_RUNS ?? 10);
const marker = "toy-bench-draw-marker";
const steps = ["init", "setup", "drawn"] as const;

requireCompiledInit();
await useCurrentBundle();
const cwd = join(tmp, "cwd");
mkdirSync(cwd);
const files = {
  text: [`${marker}.txt`, `${marker}\n`],
  org: ["notes.org", `* Notes\n${marker}\n`],
  shell: ["script.sh", `#!/bin/sh\n# ${marker}\necho hi\n`],
};
for (const [name, text] of Object.values(files)) writeFileSync(join(cwd, name), text);

// The marker is in each buffer that opens: in the directory listing as a file name, or as a line
const starts: Record<string, string[]> = {
  noarg: emacs,
  file: [...emacs, join(cwd, files.text[0])],
  org: [...emacs, join(cwd, files.org[0])],
  shell: [...emacs, join(cwd, files.shell[0])],
};

async function start(run: string[]): Promise<Partial<Record<(typeof steps)[number], number>>> {
  const env = momentsEnv(
    [{ id: "init", at: "init", form: "(float-time)" }, { id: "setup", at: "setup", form: "(float-time)" }],
    { keep: true },
  );
  const spawned = (performance.timeOrigin + performance.now()) / 1000;
  const proc = runInTerminal(run, { cwd, env, stdout: "pipe", timeout: 20_000 });
  let drawn: number | undefined;
  let screen = "";
  const decoder = new TextDecoder();
  for await (const chunk of proc.stdout) {
    screen += decoder.decode(chunk, { stream: true });
    if (screen.includes(marker)) {
      drawn = (performance.timeOrigin + performance.now()) / 1000 - spawned;
      break;
    }
  }
  // A buffer can draw before window-setup-hook, which the results wait for
  let moments = readMoments();
  for (const until = Date.now() + 5_000; moments === undefined && proc.exitCode === null && Date.now() < until; moments = readMoments()) {
    await Bun.sleep(10);
  }
  proc.kill();
  await proc.exited;
  const at = (id: string) => {
    const value = moments?.get(id)?.value;
    return value === undefined ? undefined : Number(value) - spawned;
  };
  return { init: at("init"), setup: at("setup"), drawn };
}

const cell = (s: string, w: number) => s.padEnd(w);
console.log([cell("START", 9), ...steps.map((s) => cell(s.toUpperCase(), 10)), "RUNS"].join(""));
for (const [name, run] of Object.entries(starts)) {
  const results = [];
  for (let i = 0; i < runs; i++) results.push(await start(run));
  const row = steps.map((step) => {
    const xs = results.map((r) => r[step]).filter((x) => x !== undefined);
    return cell(xs.length > 0 ? `${median(xs).toFixed(3)}s` : "-", 10);
  });
  const done = results.filter((r) => r.drawn !== undefined).length;
  console.log([cell(name, 9), ...row, `${done}/${runs}`].join(""));
}
