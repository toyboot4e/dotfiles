#!/usr/bin/env bun
// Benchmarks Emacs startup in a terminal: the median init time of EMACS_BENCH_RUNS starts
// (default 10) must be within EMACS_STARTUP_BUDGET seconds (default 0.09), scaled to a quiet
// machine. Run after `just tangle`.

import { mkdirSync } from "node:fs";
import { join } from "node:path";
import { emacs, median, requireCompiledInit, tmp, useCurrentBundle } from "./lib/emacs";
import { evalAt } from "./lib/moments";

const runs = Number(process.env.EMACS_BENCH_RUNS ?? 10);
const budget = Number(process.env.EMACS_STARTUP_BUDGET ?? 0.09);
// What the startup message reports
const initTime = "(float-time (time-subtract after-init-time before-init-time))";
// Times a fixed amount of work in the same Emacs: other programs' load slows it as much as the init
const loopTime = "(let ((s (float-time)) (n 0)) (dotimes (i 400000) (setq n (+ n (% i 7)))) (- (float-time) s))";
// Seconds `loopTime` takes on a quiet machine; measure it again on new hardware
const quietLoop = 0.049;

requireCompiledInit();
await useCurrentBundle();
const cwd = join(tmp, "cwd");
mkdirSync(cwd);

const times: number[] = [];
const raw: number[] = [];
for (let i = 0; i < runs; i++) {
  const results = await evalAt({ run: emacs, cwd }, [
    { id: "init", at: "init", form: initTime },
    { id: "loop", at: "init", form: loopTime },
  ]);
  const init = Number(results?.get("init")?.value);
  const loop = Number(results?.get("loop")?.value);
  if (Number.isNaN(init) || Number.isNaN(loop)) continue;
  raw.push(init);
  times.push(init * Math.min(1, quietLoop / loop));
}
if (times.length === 0) {
  console.log("FAIL startup: no result (Emacs failed or hung)");
  process.exit(1);
}
const mid = median(times);
const ok = mid <= budget;
console.log(`${ok ? "PASS" : "FAIL"} startup median ${mid.toFixed(3)}s ${ok ? "within" : "over"} ${budget}s (${times.length} of ${runs} runs, unscaled ${median(raw).toFixed(3)}s)`);
process.exit(ok ? 0 : 1);
