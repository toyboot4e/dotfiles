#!/usr/bin/env bun
// Checks that paging keeps the cursor on its screen row through a file of images, whose lines
// show one image row on each character: C-f, C-b, C-d and C-u, as evil binds them, and that
// C-f and C-b come back to where they started; and that zz centers it. Run after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { deflateSync } from "node:zlib";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

// A 160x320 gradient, so an image is 10x10 cells at the default cell size
function png(width: number, height: number): Buffer {
  const chunk = (type: string, data: Buffer) => { const body = Buffer.concat([Buffer.from(type), data]); const out = Buffer.alloc(body.length + 8); out.writeUInt32BE(data.length, 0); body.copy(out, 4); out.writeUInt32BE(Bun.hash.crc32(body), body.length + 4); return out; };
  const header = Buffer.alloc(13); header.writeUInt32BE(width, 0); header.writeUInt32BE(height, 4); header.set([8, 2, 0, 0, 0], 8);
  const pixels = Buffer.alloc((width * 3 + 1) * height);
  for (let y = 0; y < height; y++) for (let x = 0; x < width; x++) pixels.set([(255 * x) / width, 64, (255 * y) / height], y * (width * 3 + 1) + 1 + x * 3);
  return Buffer.concat([Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]), chunk("IHDR", header), chunk("IDAT", deflateSync(pixels)), chunk("IEND", Buffer.alloc(0))]);
}
const image = "a-rather-long-image-file-name-for-the-link.png";
writeFileSync(join(tmp, image), png(160, 320));
const org = join(tmp, "notes.org");
const body: string[] = [];
for (let i = 0; i < 8; i++) {
  for (let j = 0; j < 7; j++) body.push(`text ${i}.${j} with some words in it`);
  body.push(`[[./${image}]]`);
}
writeFileSync(org, `${body.join("\n")}\n`);
const conf = join(tmp, "tmux.conf");
writeFileSync(conf, `set -g default-terminal tmux-256color\nset -as terminal-features ",xterm-256color:RGB"\nset -g allow-passthrough all\nset -sg escape-time 20\nset -g status off\n`);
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
const keys = async (...k: string[]) => {
  Bun.spawnSync([...tmux, "send-keys", ...k]);
  await Bun.sleep(500);
};
const where = () => evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (list (cdr (posn-col-row (posn-at-point))) (point)))`);
for (let i = 0; i < 100 && evaluate(`(with-current-buffer "notes.org" (and (seq-some (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in 1 (point-max))) t))`) !== "t"; i++) await Bun.sleep(200);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
await keys("g", "g");
for (let i = 0; i < 10; i++) await keys("j");
await keys("1", "2", "l");
const start = where();
const row = (w: string) => w.slice(1).split(" ")[0];
for (const [forward, backward] of [["C-f", "C-b"], ["C-d", "C-u"]]) {
  const rows: string[] = [];
  for (let i = 0; i < 3; i++) {
    await keys(forward);
    rows.push(row(where()));
  }
  for (let i = 0; i < 3; i++) {
    await keys(backward);
    rows.push(row(where()));
  }
  check(`${forward} and ${backward} keep the cursor row`, rows.every((r) => r === row(start)), `${row(start)} then ${rows}`);
  // Evil moves the cursor by lines on C-d and C-u, and the line of an image has many rows
  if (forward === "C-f") check(`${forward} then ${backward} come back to where they started`, where() === start, `${start} then ${where()}`);
}
// zz, typed as slowly as to show which-key's popup, which shrinks the window meanwhile
for (let i = 0; i < 5; i++) await keys("j");
Bun.spawnSync([...tmux, "send-keys", "z"]);
await Bun.sleep(400);
await keys("z");
await Bun.sleep(500);
const centered = evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (list (cdr (posn-col-row (posn-at-point))) (/ (window-body-height) 2)))`);
const [cursorRow, middle] = centered.slice(1, -1).split(" ").map(Number);
check("zz centers the cursor row, which-key's popup or not", Math.abs(cursorRow - middle) <= 1, centered);

// Errors in hooks and redisplay are only logged
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "signaled" l)) (string-lines (buffer-string))) "; "))`);
check("kitty-graphics and init.org signal no error", !/kitty-graphics|toy\//.test(errors ?? ""), errors ?? "");
report(lines);
