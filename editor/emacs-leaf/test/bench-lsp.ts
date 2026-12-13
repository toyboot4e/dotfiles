#!/usr/bin/env bun
// Benchmarks how soon a file's language server is ready in a terminal Emacs (bin/emr): the
// median of EMACS_BENCH_RUNS starts (default 3) per language, from process start to the first
// frame, lsp-mode loaded, the server spawned and its reply to `initialize'. Run after `just tangle`.
//
// Each language opens a file of a real project, for its environment and server: set
// EMACS_BENCH_<LANG> to another file, or to an empty string to skip it.

import { existsSync, readFileSync, rmSync } from "node:fs";
import { homedir } from "node:os";
import { dirname, join } from "node:path";
import { emacs, median, repo, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";

const ghq = join(homedir(), "ghq/github.com/toyboot4e");
const files: Record<string, string> = {
  haskell: process.env.EMACS_BENCH_HASKELL ?? join(ghq, "toy-lib/src/Data/BinaryLifting.hs"),
  nix: process.env.EMACS_BENCH_NIX ?? join(repo, "flake.nix"),
  rust: process.env.EMACS_BENCH_RUST ?? join(ghq, "toecs/src/lib.rs"),
};
const runs = Number(process.env.EMACS_BENCH_RUNS ?? 3);
const steps = ["frame", "lsp-mode", "server", "ready"];

requireCompiledInit();
await useCurrentBundle();
const out = join(tmp, "bench-lsp.json");

async function start(file: string): Promise<Record<string, number> | undefined> {
  rmSync(out, { force: true });
  await runInTerminal([...emacs, file], {
    cwd: dirname(file),
    // As bin/emr
    env: { CARGO_TARGET_DIR: "target/ra", TOY_EMACS_PROBE: join(import.meta.dir, "bench-lsp.el"), TOY_EMACS_PROBE_OUT: out },
    timeout: 120_000,
  }).exited;
  return existsSync(out) ? JSON.parse(readFileSync(out, "utf8")) : undefined;
}

const cell = (s: string, w: number) => s.padEnd(w);
console.log([cell("LANG", 9), ...steps.map((s) => cell(s.toUpperCase(), 10)), "RUNS"].join(""));
for (const [lang, file] of Object.entries(files)) {
  if (!file) continue;
  if (!existsSync(file)) {
    console.log(`${cell(lang, 9)}skipped: no ${file}`);
    continue;
  }
  const results = [];
  for (let i = 0; i < runs; i++) {
    const r = await start(file);
    if (r) results.push(r);
  }
  const row = steps.map((step) => {
    const xs = results.map((r) => r[step]).filter((x) => x !== undefined);
    return cell(xs.length === results.length && xs.length > 0 ? `${median(xs).toFixed(2)}s` : "-", 10);
  });
  console.log([cell(lang, 9), ...row, `${results.length}/${runs}`].join(""));
}
