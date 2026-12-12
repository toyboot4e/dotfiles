#!/usr/bin/env bun
// Benchmarks Emacs startup in a terminal: the median init time of EMACS_BENCH_RUNS starts
// (default 10) must be within EMACS_STARTUP_BUDGET seconds (default 0.09). Run after `just tangle`.

import { mkdirSync } from "node:fs";
import { join } from "node:path";
import { emacs, probe, requireCompiledInit, tmp, useCurrentBundle } from "./probe";

const runs = Number(process.env.EMACS_BENCH_RUNS ?? 10);
const budget = Number(process.env.EMACS_STARTUP_BUDGET ?? 0.09);
// What the startup message reports
const initTime = "(float-time (time-subtract after-init-time before-init-time))";

requireCompiledInit();
await useCurrentBundle();
const cwd = join(tmp, "cwd");
mkdirSync(cwd);

const times: number[] = [];
for (let i = 0; i < runs; i++) {
  const value = (await probe({ run: emacs, cwd }, [{ id: "init", at: "init", form: initTime }]))?.get("init")?.value;
  if (value !== undefined) times.push(Number(value));
}
if (times.length === 0) {
  console.log("FAIL startup: no result (Emacs failed or hung)");
  process.exit(1);
}
times.sort((a, b) => a - b);
const median = times[Math.floor((times.length - 1) / 2)];
const ok = median <= budget;
console.log(`${ok ? "PASS" : "FAIL"} startup median ${median.toFixed(3)}s ${ok ? "within" : "over"} ${budget}s (${times.length} of ${runs} runs)`);
process.exit(ok ? 0 : 1);
