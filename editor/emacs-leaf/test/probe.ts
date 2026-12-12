// Starts Emacs in a terminal with `probe.el`, which evaluates forms at moments of startup.

import { existsSync, mkdtempSync, readFileSync, rmSync, statSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

export type Moment = "init" | "setup" | "first-file-draw" | "settled";
export type Eval = { id: string; at: Moment; form: string };
export type Result = { value?: string; error?: string };
export type Start = { run: string[]; cwd: string; instrument?: "processes"[] };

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
