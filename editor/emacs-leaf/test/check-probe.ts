#!/usr/bin/env bun
// Checks that the line of the cursor stays on screen while kitty-graphics probes the terminal,
// after the first frame. Run after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";
import { Screen } from "./lib/screen";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

const text = "the line of the cursor";
const file = join(tmp, "notes.txt");
writeFileSync(file, `${text}\nanother line\n`);
const conf = join(tmp, "tmux.conf");
writeFileSync(conf, "set -g default-terminal tmux-256color\nset -as terminal-features \",xterm-256color:RGB\"\nset -g allow-passthrough all\nset -g status off\n");
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", conf];
const server = join(tmp, "server");

const screen = new Screen((data) => proc.terminal?.write(data));
let parsed = Promise.resolve();
const proc = runInTerminal([...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, file], {
  cwd: tmp,
  env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
  onData: (chunk) => {
    const copy = chunk.slice();
    parsed = parsed.then(() => screen.write(copy));
  },
});
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});

const probed = () =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", "(seq-some (lambda (term) (terminal-parameter term 'kitty-graphics-text-sizing)) (terminal-list))"], {
    stdio: ["ignore", "pipe", "ignore"],
    timeout: 5_000,
  })
    .stdout.toString()
    .trim();

// The longest time the line was missing from the screen once it had been there
let seen = false;
let missing: number | undefined;
let longest = 0;
const watch = async (ms: number) => {
  for (const end = Date.now() + ms; Date.now() < end; await Bun.sleep(20)) {
    await parsed;
    if (screen.shows(text)) {
      seen = true;
      missing = undefined;
    } else if (seen) {
      missing ??= Date.now();
      longest = Math.max(longest, Date.now() - missing);
    }
  }
};
await watch(4_000);
let result = probed();
for (let i = 0; i < 30 && !/^[a-z]+$/.test(result.replace("nil", "")); i++) {
  await watch(500);
  result = probed();
}
await watch(500);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
check("kitty-graphics probes the terminal", /^(none|width|scale)$/.test(result), result);
// A redraw may take it off for a moment
check("the line of the cursor stays on screen", seen && longest < 200, seen ? `gone for ${longest} ms` : "never shown");
screen.dispose();
report(lines);
