#!/usr/bin/env bun
// Checks that the beacon of a daemon's new terminal frame fades before any key is pressed. Run
// after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { dir, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

const server = join(tmp, "server");
const file = join(tmp, "notes.txt");
writeFileSync(file, "the line of the cursor\nanother line\n");
const evaluate = (form: string) =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
// `--daemon' takes only a short name
const daemon = Bun.spawn(["emacs", `--fg-daemon=${server}`, "--init-directory", dir], { stdio: ["ignore", "ignore", "ignore"] });
process.on("exit", () => {
  evaluate("(progn (setq kill-emacs-hook nil) (kill-emacs))");
  daemon.kill();
});

const until = async (form: string, ms: number) => {
  for (const end = Date.now() + ms; Date.now() < end; await Bun.sleep(200)) {
    if (evaluate(form) === "t") return true;
  }
  return false;
};
const on = await until("(bound-and-true-p beacon-mode)", 30_000);
evaluate("(progn (defvar toy/blinks 0) (advice-add 'beacon--shine :after (lambda () (setq toy/blinks (1+ toy/blinks)))) t)");
// tmux answers the queries of Emacs, which would otherwise wait for the terminal
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", "/dev/null"];
const proc = runInTerminal([...tmux, "new-session", "emacsclient", "-t", "-s", server, file], { cwd: tmp, env: { COLORTERM: "truecolor" } });
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});
const blinked = await until("(> toy/blinks 0)", 10_000);
const faded = await until("(null beacon--ovs)", 5_000);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
check("the new frame blinks", on && blinked, `beacon-mode ${on}`);
check("the beacon fades without a key", faded, `${evaluate("(length beacon--ovs)")} overlays left`);
report(lines);
