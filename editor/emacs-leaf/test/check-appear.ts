#!/usr/bin/env bun
// Checks that the markup at the cursor shows, with the markup around it: `0` on a link described
// by code puts the cursor in the code. Run after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

const org = join(tmp, "notes.org");
writeFileSync(org, "[[https://a.org][=code=]] starts a link\n[[https://b.org][plain]] is a link\n*bold =code= text* is bold\n[[https://c.org][=one= and *two*]] has two\n");
const conf = join(tmp, "tmux.conf");
writeFileSync(conf, "set -g default-terminal tmux-256color\nset -as terminal-features \",xterm-256color:RGB\"\nset -g allow-passthrough all\nset -sg escape-time 20\nset -g status off\n");
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", conf];
const server = join(tmp, "server");
const proc = runInTerminal([...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, org], {
  cwd: tmp,
  env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
  timeout: 120_000,
});
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});
const evaluate = (form: string) =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
const keys = async (...names: string[]) => {
  for (const name of names) {
    Bun.spawnSync([...tmux, "send-keys", ...(name.length > 1 && !/^(Escape|Enter|Left|Right)$/.test(name) ? ["-l", name] : [name])]);
    await Bun.sleep(300);
  }
};
for (let i = 0; i < 150 && evaluate("(bound-and-true-p org-appear-mode)") !== "t" && evaluate('(with-current-buffer "notes.org" (bound-and-true-p org-appear-mode))') !== "t"; i++) await Bun.sleep(200);
await Bun.sleep(2_000);
const lines: string[] = [];
// Line N of the buffer as drawn, without its number
const drawn = (n: number) =>
  Bun.spawnSync([...tmux, "capture-pane", "-p"]).stdout.toString().split("\n").find((l) => new RegExp(`^\\W*${n} `).test(l))?.replace(/^\W*\d+ /, "").trim() ?? "";
const check = async (name: string, line: number, expected: string) => {
  await Bun.sleep(300);
  lines.push(drawn(line) === expected ? `PASS ${name}` : `FAIL ${name}: ${JSON.stringify(drawn(line))}`);
};
await keys("g", "g", "$");
await check("a link is closed while the cursor is off it", 1, "=code= starts a link");
await keys("0");
await check("0 opens a link described by code, and the code", 1, "[[https://a.org][=code=]] starts a link");
await keys("$");
await check("$ closes both", 1, "=code= starts a link");
await keys("j", "0");
await check("0 opens a link described by text", 2, "[[https://b.org][plain]] is a link");
await keys("j", "0", "w");
await check("code in bold text opens with the bold text", 3, "*bold =code= text* is bold");
await check("leaving a link for another line closes it", 2, "plain is a link");
await keys("j", "0");
await check("code in a longer description opens the link", 4, "[[https://c.org][=one= and *two*]] has two");
await keys("w", "w");
await check("the link stays open between the markup in its description", 4, "[[https://c.org][=one= and *two*]] has two");
await keys("$");
await check("leaving them closes all", 4, "=one= and *two* has two");
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "rror\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
lines.push(errors === '""' ? "PASS no error" : `FAIL no error: ${errors}`);
report(lines);
