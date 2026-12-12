// Starts Emacs in a terminal with `probe.el`, which evaluates forms at moments of startup,
// and judges declarative checks on the results.

import { $ } from "bun";
import { existsSync, mkdtempSync, readFileSync, rmSync, statSync, writeFileSync } from "node:fs";
import { hostname, tmpdir, userInfo } from "node:os";
import { join, resolve } from "node:path";

export type Moment = "init" | "setup" | "first-file-draw" | "settled";
export type Eval = { id: string; at: Moment; form: string };
export type Result = { value?: string; error?: string };
export type Start = { run: string[]; cwd: string; instrument?: "processes"[] };

// Passes when the printed value of `form` at `at` is `is`, equals its value at `same`, or is
// a number of at most `atMost`
export type Probe = { name: string; at: Moment; form: string } & ({ is: string } | { same: Moment } | { atMost: number });
// A probe in the start named `in`
export type Check<In extends string = string> = Probe & { in: In };

export const dir = resolve(import.meta.dir, "..");
export const repo = resolve(dir, "../..");
export const tmp = mkdtempSync(join(tmpdir(), "emacs-check-"));
export const emacs = ["emacs", "-nw", "--init-directory", dir];

process.on("exit", () => rmSync(tmp, { recursive: true, force: true }));

export function requireCompiledInit() {
  const elc = join(dir, "init.elc");
  if (!existsSync(elc) || statSync(join(dir, "init.el")).mtimeMs > statSync(elc).mtimeMs) {
    console.error("init.elc is missing or stale: run just tangle");
    process.exit(1);
  }
}

// The package bundle of the working tree rather than the activated one, so checks see the
// config as written. $TOY_EMACS_BUNDLE overrides it.
export async function useCurrentBundle(): Promise<string> {
  let bundle = process.env.TOY_EMACS_BUNDLE;
  if (bundle === undefined) {
    const { username } = userInfo();
    const host = process.platform === "darwin" ? `darwinConfigurations.${username}` : `nixosConfigurations.${hostname().split(".")[0]}`;
    const attr = `${host}.config.home-manager.users.${username}.xdg.dataFile."emacs/toy-bundle".source`;
    const r = await $`nix build --no-link --print-out-paths ${`${repo}#${attr}`}`.quiet().nothrow();
    if (r.exitCode !== 0) {
      console.error(`cannot build the package bundle:\n${r.stderr.toString().trim()}`);
      process.exit(1);
    }
    bundle = r.stdout.toString().trim();
  }
  process.env.TOY_EMACS_BUNDLE = bundle;
  return bundle;
}

const shellQuote = (s: string) => `'${s.replaceAll("'", `'\\''`)}'`;

// Emacs needs a terminal; `script` gives it one. An id whose moment never came is missing.
export async function probe(start: Start, evals: Eval[]): Promise<Map<string, Result> | undefined> {
  const spec = join(tmp, "spec.json");
  const out = join(tmp, "out.json");
  writeFileSync(spec, JSON.stringify({ evals, instrument: start.instrument ?? [] }));
  rmSync(out, { force: true });
  const cmd = process.platform === "darwin"
    ? ["script", "-q", "/dev/null", ...start.run]
    : ["script", "-qec", start.run.map(shellQuote).join(" "), "/dev/null"];
  const proc = Bun.spawn(cmd, {
    cwd: start.cwd,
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
  if (!existsSync(out)) return undefined;
  return new Map(Object.entries(JSON.parse(readFileSync(out, "utf8")) as Record<string, Result>));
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
  const results = await probe(start, evals);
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
