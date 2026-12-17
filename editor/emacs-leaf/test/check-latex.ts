#!/usr/bin/env bun
// Checks that the LaTeX logos render in math as they do in text, without the stray character that
// their \@ leaves in math. Run after `just tangle`.

import { $ } from "bun";
import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

const org = join(tmp, "notes.org");
const fragments = ["$\\LaTeX$", "$\\text{\\LaTeX}$", "\\(\\TeX\\)", "\\(\\text{\\TeX}\\)", "$x^2$"];
writeFileSync(org, `first\n${fragments.join(" and ")}\n`);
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
const files = () =>
  evaluate(`(with-current-buffer "notes.org" (mapconcat (lambda (o) (overlay-get o 'kitty-graphics-file)) (seq-sort-by #'overlay-start #'< (seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in (point-min) (point-max)))) "|"))`)
    .replace(/^"|"$/g, "")
    .split("|")
    .filter(Boolean);
for (let i = 0; i < 300 && files().length < fragments.length; i++) await Bun.sleep(200);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
const made = files();
check("every fragment shows as an image", made.length === fragments.length, made.join(", "));
const pixels = await Promise.all(made.map(async (file) => (await $`magick ${file} -format ${"%wx%h %#"} info:`.nothrow().text()).trim()));
check("LaTeX in math is the logo of text", pixels[0] !== undefined && pixels[0] === pixels[1], pixels.join(", "));
check("TeX in math is the logo of text", pixels[2] !== undefined && pixels[2] === pixels[3], pixels.join(", "));
if (process.env.OUT) for (const [i, file] of made.entries()) await $`cp ${file} ${process.env.OUT}/${i}.png`;
report(lines);
