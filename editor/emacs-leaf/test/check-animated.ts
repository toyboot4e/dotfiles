#!/usr/bin/env bun
// Checks that an org file shows the first frame of the videos it links to, and a badge on these
// and on animated images, which show as stills. Run after `just tangle`.

import { $ } from "bun";
import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

// Red, then blue
$.cwd(tmp);
await $`ffmpeg -loglevel error -f lavfi -i color=red:s=320x160:d=0.2 -f lavfi -i color=blue:s=320x160:d=1 -filter_complex [0][1]concat=n=2 -pix_fmt yuv420p clip.mp4`;
await $`magick -size 320x160 xc:red xc:blue -loop 0 loop.gif`;
await $`magick -size 320x160 -delay 10 xc:red xc:blue once.gif`;
await $`magick -size 320x160 xc:red xc:blue moving.webp`;
await $`magick -size 320x160 xc:red still.gif`;
await $`magick -size 320x160 xc:red still.webp`;
await $`magick -size 320x160 xc:red still.png`;
const files: [string, string][] = [
  ["clip.mp4", "► mp4"],
  ["loop.gif", "► gif"],
  ["once.gif", "► gif"],
  ["moving.webp", "► webp"],
  ["still.gif", ""],
  ["still.webp", ""],
  ["still.png", ""],
];
const org = join(tmp, "notes.org");
writeFileSync(org, `first\n\n${files.map(([file]) => `[[./${file}]]\n`).join("\n")}`);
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
const previews = `(with-current-buffer "notes.org" (seq-sort-by #'overlay-start #'< (seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in (point-min) (point-max)))))`;
for (let i = 0; i < 150 && evaluate(`(length ${previews})`) !== String(files.length); i++) await Bun.sleep(200);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
// The text on the first row of each image
const shown = evaluate(
  `(mapconcat (lambda (o) (with-current-buffer "notes.org" (format "%s=%s" (buffer-substring-no-properties (+ 4 (overlay-start o)) (string-trim-right-position o)) (string-trim (replace-regexp-in-string "[^ -~►]" "" (car (string-lines (substring-no-properties (get-char-property (overlay-start o) 'display))))))))) ${previews} "|")`.replace(
    "(string-trim-right-position o)",
    "(save-excursion (goto-char (overlay-start o)) (search-forward \"]]\") (- (point) 2))",
  ),
)
  .replace(/^"|"$/g, "")
  .split("|");
for (const [file, badge] of files) check(`${file} shows ${badge ? `the badge ${badge}` : "no badge"}`, shown.includes(`${file}=${badge}`), shown.join(", "));
const frame = evaluate(`(overlay-get (car ${previews}) 'kitty-graphics-file)`).replace(/"/g, "");
const color = frame.endsWith(".png") ? (await $`magick ${frame} -format ${"%[pixel:p{10,10}]"} info:`.nothrow().text()).trim() : "";
check("a video shows its first frame", /^s?rgb\(25\d,\d,\d\)$|^red$/.test(color), `${frame}: ${color}`);
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "rror\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
check("no error", errors === '""', errors);
report(lines);
