#!/usr/bin/env bun
// Checks that an org file shows the first frame of the videos it links to, with a badge, and loops
// the animated images while they are in sight. Run after `just tangle`.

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
await $`magick -size 320x160 -delay 10 xc:red xc:blue moving.webp`;
await $`ffmpeg -loglevel error -i once.gif -f apng moving.png`;
await $`magick -size 320x160 xc:red still.gif`;
await $`magick -size 320x160 xc:red still.webp`;
await $`magick -size 320x160 xc:red still.png`;
const files: [string, string][] = [
  ["clip.mp4", "► mp4"],
  ["loop.gif", ""],
  ["once.gif", ""],
  ["moving.webp", ""],
  ["moving.png", ""],
  ["still.gif", ""],
  ["still.webp", ""],
  ["still.png", ""],
];
const org = join(tmp, "notes.org");
writeFileSync(org, `first\n\n${files.map(([file]) => `[[./${file}]]\n`).join("\n")}`);
const conf = join(tmp, "tmux.conf");
writeFileSync(conf, "set -g default-terminal tmux-256color\nset -as terminal-features \",xterm-256color:RGB\"\nset -g allow-passthrough all\nset -g focus-events on\nset -sg escape-time 20\nset -g status off\n");
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", conf];
const server = join(tmp, "server");
// The frames that the terminal got of each image, by the file that each is in
const frames = new Map<number, string[]>();
const decoder = new TextDecoder();
let pending = "";
const onData = (chunk: Uint8Array) => {
  pending += decoder.decode(chunk, { stream: true });
  let last = 0;
  for (const match of pending.matchAll(/\x1b_Ga=t,f=100,t=f,i=(\d+),q=2;([^\x1b]*)\x1b/g)) {
    const id = Number(match[1]);
    frames.set(id, [...(frames.get(id) ?? []), atob(match[2])]);
    last = match.index + match[0].length;
  }
  pending = pending.slice(Math.max(last, pending.length - 4096));
};
const proc = runInTerminal([...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, org], {
  cwd: tmp,
  env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
  timeout: 120_000,
  onData,
});
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});
const evaluate = (form: string) =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
const previews = `(with-current-buffer "notes.org" (seq-sort-by #'overlay-start #'< (seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in (point-min) (point-max)))))`;
for (let i = 0; i < 150 && evaluate(`(length ${previews})`) !== String(files.length); i++) await Bun.sleep(200);

const ids = evaluate(`(mapcar (lambda (o) (overlay-get o 'kitty-graphics-id)) ${previews})`).replace(/[()]/g, "").split(" ").map(Number);
const count = (file: string) => frames.get(ids[files.findIndex(([name]) => name === file)])?.length ?? 0;
const moving = ["loop.gif", "once.gif", "moving.webp", "moving.png"];
// Those that fit the window, as it shows one at a time
const loops: Record<string, number> = {};
for (const file of moving) {
  evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (goto-char (point-min)) (search-forward "${file}") (forward-line 1) (recenter -1) (redisplay t))`);
  for (let i = 0; i < 50 && count(file) < 6; i++) await Bun.sleep(100);
  loops[file] = count(file);
}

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
for (const file of moving) check(`${file} loops`, loops[file] >= 6, String(loops[file]));
const loop = frames.get(ids[files.findIndex(([name]) => name === "once.gif")]) ?? [];
check("the frames take turns", new Set(loop).size === 2 && loop.every((frame, i) => i === 0 || frame !== loop[i - 1]), loop.join(" "));
const sent = () => [...frames.values()].reduce((sum, all) => sum + all.length, 0);
const rests = async (): Promise<number> => {
  await Bun.sleep(800);
  const before = sent();
  await Bun.sleep(800);
  return sent() - before;
};
Bun.spawnSync([...tmux, "new-window", "sleep 100"]);
check("images rest in a tmux window out of sight", (await rests()) === 0, String(sent()));
Bun.spawnSync([...tmux, "select-window", "-t", "0"]);
check("they move once it is back", (await rests()) > 0, String(sent()));
evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (switch-to-buffer "*scratch*") (redisplay t))`);
check("images rest in a buffer out of sight", (await rests()) === 0, String(sent()));
evaluate(`(with-selected-window (get-buffer-window "*scratch*" t) (switch-to-buffer "notes.org") (redisplay t))`);
check("they move once it shows", (await rests()) > 0, String(sent()));
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "rror\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
check("no error", errors === '""', errors);
report(lines);
