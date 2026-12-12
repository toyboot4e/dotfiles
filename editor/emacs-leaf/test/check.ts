#!/usr/bin/env bun
// Checks Emacs startup in a terminal: lazy loading, startup time and behavior.
// Run after `just tangle`. EMACS_STARTUP_BUDGET (seconds) and EMACS_BENCH_RUNS override defaults.
//
// Each case starts Emacs once, or `repeat` times, with `probe.el`, which evaluates the checks'
// forms at their moment of startup. A check passes when the printed value of its form is
// `is`, or equals the value of the same form at the moment `same`.

import { existsSync, mkdtempSync, rmSync, statSync, writeFileSync, readFileSync, mkdirSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

type Moment = "init" | "setup" | "first-file-draw" | "settled";
type Check = { name: string; at: Moment; form: string } & ({ is: string } | { same: Moment });
type Case = {
  name: string;
  run: string[];
  cwd: string;
  instrument?: "processes"[];
  checks: Check[];
};
type Bench = { name: string; run: string[]; cwd: string; repeat: number; at: Moment; form: string; medianMax: number };

const dir = resolve(import.meta.dir, "..");
const repo = resolve(dir, "../..");
const tmp = mkdtempSync(join(tmpdir(), "emacs-check-"));
const cwd = join(tmp, "cwd");
const file = join(tmp, "file.txt");
const emacs = ["emacs", "-nw", "--init-directory", dir];

// Init must not load these nor spawn processes: they belong after the first frame or on first use
const unloaded = [
  "evil", "evil-core", "org", "org-ai", "magit", "transient", "nerd-icons", "finder-inf",
  "centaur-tabs", "projectile", "doom-modeline", "vertico", "marginalia", "consult", "corfu",
  "embark", "envrc", "editorconfig", "lsp-mode", "eglot", "flycheck", "treesit", "go-mode",
  "hydra", "undo-tree", "diff-hl", "dired", "tempel", "leaf-keywords",
];

const tabLineKept: Check = {
  name: "tab line keeps its height after startup",
  at: "settled",
  form: "(window-tab-line-height)",
  same: "setup",
};

const cases: Case[] = [
  {
    name: "lazy",
    run: emacs,
    cwd,
    instrument: ["processes"],
    checks: [
      ...unloaded.map((f): Check => ({ name: `init does not load ${f}`, at: "init", form: `(featurep '${f})`, is: "nil" })),
      { name: "init spawns no process", at: "init", form: "(reverse toy-probe-processes)", is: "nil" },
    ],
  },
  {
    name: "noarg",
    run: emacs,
    cwd,
    checks: [
      { name: "evil is in normal state", at: "settled", form: "(bound-and-true-p evil-state)", is: "normal" },
      tabLineKept,
      { name: "opens dired", at: "settled", form: "major-mode", is: "dired-mode" },
      { name: "reserves the tab line", at: "settled", form: "(window-tab-line-height)", is: "1" },
      { name: "x is the blackhole delete", at: "settled", form: `(keymap-lookup evil-normal-state-map "x")`, is: "toy/null-x" },
    ],
  },
  {
    name: "file",
    run: [...emacs, file],
    cwd,
    checks: [
      { name: "evil is in normal state", at: "settled", form: "(bound-and-true-p evil-state)", is: "normal" },
      tabLineKept,
      { name: "visits the file", at: "settled", form: "major-mode", is: "text-mode" },
      { name: "draws the file before loading evil", at: "first-file-draw", form: "(featurep 'evil)", is: "nil" },
      { name: "keeps its margins after the first frame", at: "settled", form: "(window-margins)", same: "first-file-draw" },
      { name: "reserves the tab line", at: "settled", form: "(window-tab-line-height)", is: "1" },
    ],
  },
  {
    name: "eg",
    run: [join(repo, "bin/eg")],
    cwd: repo,
    checks: [
      { name: "evil is in normal state", at: "settled", form: "(bound-and-true-p evil-state)", is: "normal" },
      tabLineKept,
      { name: "opens magit status", at: "settled", form: "major-mode", is: "magit-status-mode" },
      { name: "has no tab line", at: "settled", form: "(window-tab-line-height)", is: "0" },
      { name: "x discards", at: "settled", form: `(key-binding "x")`, is: "magit-discard" },
    ],
  },
  {
    name: "egl",
    run: [join(repo, "bin/egl")],
    cwd: repo,
    checks: [
      { name: "evil is in normal state", at: "settled", form: "(bound-and-true-p evil-state)", is: "normal" },
      tabLineKept,
      { name: "opens the magit log", at: "settled", form: "major-mode", is: "magit-log-mode" },
      { name: "has no tab line", at: "settled", form: "(window-tab-line-height)", is: "0" },
      { name: "q returns to magit status", at: "settled", form: "(progn (magit-mode-bury-buffer) major-mode)", is: "magit-status-mode" },
    ],
  },
];

const bench: Bench = {
  name: "startup",
  run: emacs,
  cwd,
  repeat: Number(process.env.EMACS_BENCH_RUNS ?? 10),
  at: "init",
  form: "(float-time (time-subtract after-init-time before-init-time))",
  medianMax: Number(process.env.EMACS_STARTUP_BUDGET ?? 0.09),
};

type Eval = { id: string; at: Moment; form: string };
type Result = { value?: string; error?: string };

const shellQuote = (s: string) => `'${s.replaceAll("'", `'\\''`)}'`;

// Emacs needs a terminal; `script` gives it one
async function runProbe(run: string[], at: string, evals: Eval[], instrument: string[] = []): Promise<Map<string, Result>> {
  const spec = join(tmp, "spec.json");
  const out = join(tmp, "out.json");
  writeFileSync(spec, JSON.stringify({ evals, instrument }));
  rmSync(out, { force: true });
  const cmd = process.platform === "darwin"
    ? ["script", "-q", "/dev/null", ...run]
    : ["script", "-qec", run.map(shellQuote).join(" "), "/dev/null"];
  const proc = Bun.spawn(cmd, {
    cwd: at,
    env: {
      ...process.env,
      TERM: "xterm-256color",
      TOY_EMACS_PROBE: join(import.meta.dir, "probe.el"),
      TOY_EMACS_PROBE_SPEC: spec,
      TOY_EMACS_PROBE_OUT: out,
    },
    stdin: "ignore",
    stdout: "ignore",
    stderr: "ignore",
    timeout: 60_000,
  });
  await proc.exited;
  if (!existsSync(out)) return new Map();
  return new Map(Object.entries(JSON.parse(readFileSync(out, "utf8")) as Record<string, Result>));
}

function verdict(label: string, check: Check, results: Map<string, Result>, i: number): string {
  const actual = results.get(`${i}`);
  const describe = (r: Result | undefined, at: Moment) =>
    r === undefined ? `${at} never came` : r.error !== undefined ? `error: ${r.error}` : r.value!;
  if (actual?.value === undefined) return `FAIL ${label}: ${describe(actual, check.at)}`;
  if ("is" in check) {
    return actual.value === check.is ? `PASS ${label}` : `FAIL ${label}: ${actual.value}`;
  }
  const other = results.get(`${i}@`);
  return other?.value === actual.value
    ? `PASS ${label}`
    : `FAIL ${label}: ${describe(other, check.same)} at ${check.same}, ${actual.value} at ${check.at}`;
}

async function runCase(c: Case): Promise<string[]> {
  const evals = c.checks.flatMap((check, i): Eval[] => [
    { id: `${i}`, at: check.at, form: check.form },
    ...("same" in check ? [{ id: `${i}@`, at: check.same, form: check.form }] : []),
  ]);
  const results = await runProbe(c.run, c.cwd, evals, c.instrument);
  if (results.size === 0) return [`FAIL ${c.name}: no result (Emacs failed or hung)`];
  return c.checks.map((check, i) => verdict(`${c.name}: ${check.name}`, check, results, i));
}

async function runBench(b: Bench): Promise<string[]> {
  const times: number[] = [];
  for (let i = 0; i < b.repeat; i++) {
    const value = (await runProbe(b.run, b.cwd, [{ id: "0", at: b.at, form: b.form }])).get("0")?.value;
    if (value !== undefined) times.push(Number(value));
  }
  if (times.length === 0) return [`FAIL ${b.name}: no result (Emacs failed or hung)`];
  times.sort((x, y) => x - y);
  const median = times[Math.floor((times.length - 1) / 2)];
  return [median <= b.medianMax
    ? `PASS ${b.name} median ${median}s within ${b.medianMax}s`
    : `FAIL ${b.name} median ${median}s over ${b.medianMax}s`];
}

const elc = join(dir, "init.elc");
if (!existsSync(elc) || statSync(join(dir, "init.el")).mtimeMs > statSync(elc).mtimeMs) {
  console.error("init.elc is missing or stale: run just tangle");
  process.exit(1);
}

mkdirSync(cwd);
writeFileSync(file, "");
const lines: string[] = [];
try {
  for (const c of cases) lines.push(...(await runCase(c)));
  lines.push(...(await runBench(bench)));
} finally {
  rmSync(tmp, { recursive: true, force: true });
}

for (const line of lines) if (!line.startsWith("PASS")) console.log(line);
const failed = lines.filter((l) => l.startsWith("FAIL")).length;
console.log(`${lines.length - failed} passed, ${failed} failed`);
process.exit(failed > 0 ? 1 : 0);
