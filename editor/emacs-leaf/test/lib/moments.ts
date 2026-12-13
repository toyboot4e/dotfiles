// Evaluates Elisp forms at moments of a terminal Emacs startup, through `moments.el`, and
// judges declarative checks on the results.

import { existsSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { runInTerminal, tmp } from "./emacs";

export type Moment = "init" | "setup" | "first-file-draw" | "settled";
export type Eval = { id: string; at: Moment; form: string };
export type Result = { value?: string; error?: string };
export type Start = { run: string[]; cwd: string; instrument?: "processes"[] };

// Passes when the printed value of `form` at `at` is `is`, equals its value at `same`, or is
// a number of at most `atMost`
export type Probe = { name: string; at: Moment; form: string } & ({ is: string } | { same: Moment } | { atMost: number });
// A probe in the start named `in`
export type Check<In extends string = string> = Probe & { in: In };

const spec = join(tmp, "moments-spec.json");
const out = join(tmp, "moments-out.json");

// The env that makes Emacs load `moments.el` for `evals`. With `keep`, Emacs keeps running
// after it writes the results.
export function momentsEnv(evals: Eval[], opts: { instrument?: "processes"[]; keep?: boolean } = {}): Record<string, string> {
  writeFileSync(spec, JSON.stringify({ evals, instrument: opts.instrument ?? [], keep: opts.keep ?? false }));
  rmSync(out, { force: true });
  return { TOY_EMACS_PROBE: join(import.meta.dir, "moments.el"), TOY_EMACS_PROBE_SPEC: spec, TOY_EMACS_PROBE_OUT: out };
}

// An id whose moment never came is missing
export function readMoments(): Map<string, Result> | undefined {
  if (!existsSync(out)) return undefined;
  return new Map(Object.entries(JSON.parse(readFileSync(out, "utf8")) as Record<string, Result>));
}

export async function evalAt(start: Start, evals: Eval[]): Promise<Map<string, Result> | undefined> {
  const env = momentsEnv(evals, { instrument: start.instrument });
  await runInTerminal(start.run, { cwd: start.cwd, env }).exited;
  return readMoments();
}

function verdict(label: string, check: Probe, results: Map<string, Result>, id: string): string {
  const describe = (r: Result | undefined, at: Moment) =>
    r === undefined ? `${at} never came` : r.error !== undefined ? `error: ${r.error}` : r.value!;
  const actual = results.get(id);
  if (actual?.value === undefined) return `FAIL ${label}: ${describe(actual, check.at)}`;
  if ("is" in check) return actual.value === check.is ? `PASS ${label}` : `FAIL ${label}: ${actual.value}`;
  if ("atMost" in check) {
    return Number(actual.value) <= check.atMost ? `PASS ${label}` : `FAIL ${label}: ${actual.value}, over ${check.atMost}`;
  }
  const other = results.get(`${id}@`);
  return other?.value === actual.value
    ? `PASS ${label}`
    : `FAIL ${label}: ${describe(other, check.same)} at ${check.same}, ${actual.value} at ${check.at}`;
}

// Starts Emacs once, for all the probes
export async function runStart(name: string, start: Start, probes: { check: Probe; label: string }[]): Promise<string[]> {
  const mine = probes.map((p, i) => ({ ...p, id: `${i}` }));
  const evals = mine.flatMap(({ check, id }): Eval[] => [
    { id, at: check.at, form: check.form },
    ...("same" in check ? [{ id: `${id}@`, at: check.same, form: check.form }] : []),
  ]);
  const results = await evalAt(start, evals);
  if (results === undefined) return [`FAIL ${name}: no result (Emacs failed or hung)`];
  return mine.map(({ check, id, label }) => verdict(label, check, results, id));
}

// Starts each start once, for all its checks
export async function runChecks<In extends string>(
  starts: Record<In, Start>,
  checks: { check: Check<In>; label: string }[],
): Promise<string[]> {
  const lines: string[] = [];
  for (const [name, start] of Object.entries(starts) as [In, Start][]) {
    const mine = checks.filter(({ check }) => check.in === name);
    if (mine.length > 0) lines.push(...(await runStart(name, start, mine)));
  }
  return lines;
}

export function report(lines: string[]): never {
  for (const line of lines) if (!line.startsWith("PASS")) console.log(line);
  const failed = lines.filter((l) => l.startsWith("FAIL")).length;
  console.log(`${lines.length - failed} passed, ${failed} failed`);
  process.exit(failed > 0 ? 1 : 0);
}
