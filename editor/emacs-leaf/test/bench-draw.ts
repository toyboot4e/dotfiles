#!/usr/bin/env bun
// Benchmarks how soon a terminal Emacs shows the buffer it opens: the median, in seconds from
// spawning Emacs (or, for em, its emacsclient), of when init ends, when `window-setup-hook' ends
// and when the terminal first shows the text of the buffer. A headless xterm.js plays the
// terminal. Plain starts run EMACS_BENCH_RUNS times (default 10); em starts claim one of
// EMACS_BENCH_EM_RUNS daemons each (default 5), which preload as bin/em's do and idle until
// their deferred work is done. Run after `just tangle`.

import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { dir, emacs, median, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { momentsEnv, readMoments } from "./lib/moments";
import { Screen } from "./lib/screen";

const runs = Number(process.env.EMACS_BENCH_RUNS ?? 10);
const emRuns = Number(process.env.EMACS_BENCH_EM_RUNS ?? 5);
const marker = "toy-bench-draw-marker";
const steps = ["init", "setup", "drawn"] as const;
type Times = Partial<Record<(typeof steps)[number], number>>;

requireCompiledInit();
await useCurrentBundle();
const cwd = join(tmp, "cwd");
mkdirSync(cwd);

// The marker names no buffer, or the tab line would show it before the buffer draws
const files = {
  listed: [marker, ""],
  text: ["notes.txt", `${marker}\n`],
  org: ["notes.org", `* Notes\n${marker}\n`],
  shell: ["script.sh", `#!/bin/sh\n# ${marker}\necho hi\n`],
};
for (const [name, text] of Object.values(files)) writeFileSync(join(cwd, name), text);

// The marker is in the text of each buffer that opens: the directory listing, or the file.
// An earlier frame may show another buffer.
const starts: Record<string, string | undefined> = {
  noarg: undefined,
  file: join(cwd, files.text[0]),
  org: join(cwd, files.org[0]),
  shell: join(cwd, files.shell[0]),
};

const now = () => (performance.timeOrigin + performance.now()) / 1000;

const until = async (ok: () => boolean, ms: number) => {
  for (const end = Date.now() + ms; !ok(); await Bun.sleep(20)) {
    if (Date.now() > end) return false;
  }
  return true;
};

// Runs `run` in a terminal; `drawn` is when, in seconds from the spawn, the screen first
// shows the marker, or undefined if it never does
function watch(run: string[], env: Record<string, string>) {
  let resolveDrawn!: (at: number | undefined) => void;
  const drawn = new Promise<number | undefined>((resolve) => (resolveDrawn = resolve));
  const screen = new Screen((data) => proc.terminal?.write(data));
  let parsed = Promise.resolve();
  const spawned = now();
  const proc = runInTerminal(run, {
    cwd,
    env,
    timeout: 30_000,
    onData: (chunk) => {
      const at = now() - spawned;
      const copy = chunk.slice();
      parsed = parsed.then(() => screen.write(copy)).then(() => {
        if (screen.shows(marker)) resolveDrawn(at);
      });
    },
  });
  proc.exited.then(() => parsed.then(() => resolveDrawn(undefined)));
  return { proc, spawned, drawn, screen };
}

async function plain(file: string | undefined): Promise<Times> {
  const env = momentsEnv(
    [{ id: "init", at: "init", form: "(float-time)" }, { id: "setup", at: "setup", form: "(float-time)" }],
    { keep: true },
  );
  const { proc, spawned, drawn, screen } = watch(file ? [...emacs, file] : emacs, env);
  const at = await drawn;
  // A buffer can draw before window-setup-hook, which the results wait for
  let moments = readMoments();
  await until(() => (moments = readMoments()) !== undefined || proc.exitCode !== null, 5_000);
  proc.kill();
  await proc.exited;
  screen.dispose();
  const time = (id: string) => {
    const value = moments?.get(id)?.value;
    return value === undefined ? undefined : Number(value) - spawned;
  };
  return { init: time("init"), setup: time("setup"), drawn: at };
}

// Unix socket paths are short, and the test directory is deep
const run = mkdtempSync("/tmp/emacs-bench-");
const sockets = join(run, "emacs");
mkdirSync(sockets, { mode: 0o700 });
const daemonEnv = { XDG_RUNTIME_DIR: run };
// A daemon stuck in a prompt answers no emacsclient, so each is killed by pid
const daemonPids = new Set<number>();
const killDaemon = (pid: number) => {
  try {
    process.kill(pid, "SIGKILL");
  } catch {}
  daemonPids.delete(pid);
};
process.on("exit", () => {
  daemonPids.forEach(killDaemon);
  rmSync(run, { recursive: true, force: true });
});
for (const signal of ["SIGINT", "SIGTERM", "SIGHUP"] as const) process.on(signal, () => process.exit(1));

const evaluate = (socket: string, form: string) => {
  const r = Bun.spawnSync(["emacsclient", "-s", socket, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 5_000 });
  return r.exitCode === 0 ? r.stdout.toString().trim() : undefined;
};

type Daemon = { socket: string; pid: number };

// Starts a daemon as bin/em does and claims it once it idles, or gives undefined
async function daemon(): Promise<Daemon | undefined> {
  const id = Math.random().toString(36).slice(2, 10);
  writeFileSync(join(sockets, `ep-${id}.stamp`), "");
  await Bun.spawn(["emacs", `--bg-daemon=ep-starting-${id}`, "--init-directory", dir, "-l", join(dir, "ep.el")], {
    cwd,
    env: { ...process.env, ...daemonEnv },
    stdio: ["ignore", "ignore", "ignore"],
  }).exited;
  // Preloading can keep it from answering emacsclient
  const pid = Number(Bun.spawnSync(["pgrep", "-f", `ep-starting-${id} --init-directory`]).stdout.toString().trim());
  if (!pid) return undefined;
  daemonPids.add(pid);
  const pool = join(sockets, `ep-pool-${id}`);
  const idle = "(and (null toy/deferred) (not toy/deferred--running))";
  if (!(await until(() => existsSync(pool) && evaluate(pool, idle) === "t", 180_000))) {
    killDaemon(pid);
    return undefined;
  }
  const socket = join(sockets, `ep-used-${id}`);
  renameSync(pool, socket);
  return { socket, pid };
}

async function em(daemon: Daemon | undefined, file: string | undefined): Promise<Times> {
  if (daemon === undefined) return {};
  const client = file ? [file] : ["--eval", "(ep-start)"];
  const { proc, drawn, screen } = watch(["emacsclient", "-t", "-s", daemon.socket, ...client], { ...daemonEnv, PWD: cwd });
  const at = await drawn;
  killDaemon(daemon.pid);
  proc.kill();
  await proc.exited;
  screen.dispose();
  return { drawn: at };
}

const cell = (s: string, w: number) => s.padEnd(w);
const row = (name: string, results: Times[], of: number) => {
  const cells = steps.map((step) => {
    const xs = results.map((r) => r[step]).filter((x) => x !== undefined);
    return cell(xs.length > 0 ? `${median(xs).toFixed(3)}s` : "-", 10);
  });
  const done = results.filter((r) => r.drawn !== undefined).length;
  console.log([cell(name, 11), ...cells, `${done}/${of}`].join(""));
};

console.log([cell("START", 11), ...steps.map((s) => cell(s.toUpperCase(), 10)), "RUNS"].join(""));
for (const [name, file] of Object.entries(starts)) {
  const results: Times[] = [];
  for (let i = 0; i < runs; i++) results.push(await plain(file));
  row(name, results, runs);
}
for (const [name, file] of Object.entries(starts)) {
  // Each serves one session, as bin/em's do; they all idle before the first one is timed
  const daemons = await Promise.all(Array.from({ length: emRuns }, daemon));
  const results: Times[] = [];
  for (const d of daemons) results.push(await em(d, file));
  row(`em ${name}`, results, emRuns);
}
