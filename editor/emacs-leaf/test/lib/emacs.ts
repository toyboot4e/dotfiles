// Starts the config's Emacs in a terminal, for the checks and benchmarks of test/.

import { $ } from "bun";
import { existsSync, mkdtempSync, rmSync, statSync } from "node:fs";
import { hostname, tmpdir, userInfo } from "node:os";
import { join, resolve } from "node:path";

export const dir = resolve(import.meta.dir, "../..");
export const repo = resolve(dir, "../..");
export const tmp = mkdtempSync(join(tmpdir(), "emacs-test-"));
export const emacs = ["emacs", "-nw", "--init-directory", dir];

process.on("exit", () => rmSync(tmp, { recursive: true, force: true }));

export function requireCompiledInit() {
  const elc = join(dir, "init.elc");
  if (!existsSync(elc) || statSync(join(dir, "init.el")).mtimeMs > statSync(elc).mtimeMs) {
    console.error("init.elc is missing or stale: run just tangle");
    process.exit(1);
  }
}

// The package bundle of the working tree rather than the activated one, so tests see the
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

export type Terminal = {
  cwd: string;
  env?: Record<string, string>;
  timeout?: number;
  // "pipe" to read what Emacs draws
  stdout?: "pipe" | "ignore";
};

// Emacs needs a terminal; `script` gives it one. Its stdin must not be a pipe, or `script`
// passes nothing through.
export function runInTerminal(run: string[], t: Terminal) {
  const cmd = process.platform === "darwin"
    ? ["script", "-q", "/dev/null", ...run]
    : ["script", "-qec", run.map(shellQuote).join(" "), "/dev/null"];
  return Bun.spawn(cmd, {
    cwd: t.cwd,
    env: { ...process.env, TERM: "xterm-256color", ...t.env },
    stdin: "ignore",
    stdout: t.stdout ?? "ignore",
    stderr: "ignore",
    timeout: t.timeout ?? 60_000,
  });
}

export const median = (xs: number[]) => [...xs].sort((a, b) => a - b)[Math.floor((xs.length - 1) / 2)];
