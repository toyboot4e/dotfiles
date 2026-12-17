#!/usr/bin/env bun
// Checks that a window scrolled into an image keeps its place while its tmux pane zooms out of
// view and back, as tool/tmux/bindings.conf moves between zoomed panes: the pane shrinks
// meanwhile, which scrolls point into view. Both splits are checked: a side by side one changes
// the width of the window, a stacked one its height. Run after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { deflateSync } from "node:zlib";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

// A 160x640 gradient, so the image is 10x20 cells at the default cell size
function png(width: number, height: number): Buffer {
  const chunk = (type: string, data: Buffer) => {
    const body = Buffer.concat([Buffer.from(type), data]);
    const out = Buffer.alloc(body.length + 8);
    out.writeUInt32BE(data.length, 0);
    body.copy(out, 4);
    out.writeUInt32BE(Bun.hash.crc32(body), body.length + 4);
    return out;
  };
  const header = Buffer.alloc(13);
  header.writeUInt32BE(width, 0);
  header.writeUInt32BE(height, 4);
  header.set([8, 2, 0, 0, 0], 8);
  const pixels = Buffer.alloc((width * 3 + 1) * height);
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) pixels.set([(255 * x) / width, 64, (255 * y) / height], y * (width * 3 + 1) + 1 + x * 3);
  }
  const signature = Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]);
  return Buffer.concat([signature, chunk("IHDR", header), chunk("IDAT", deflateSync(pixels)), chunk("IEND", Buffer.alloc(0))]);
}

// A link at least as long as the image is tall, as org links usually are
const image = "a-rather-long-image-file-name-for-the-link.png";
writeFileSync(join(tmp, image), png(160, 640));
const org = join(tmp, "notes.org");
writeFileSync(org, `intro\n[[./${image}]]\n${Array.from({ length: 60 }, (_, i) => `line ${i}`).join("\n")}\n`);
const conf = join(tmp, "tmux.conf");
writeFileSync(
  conf,
  `set -g default-terminal tmux-256color
set -as terminal-features ",xterm-256color:RGB"
set -g allow-passthrough all
set -g focus-events on
set -sg escape-time 20
set -g status off
`,
);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);

for (const split of ["-h", "-v"]) {
  const tmux = ["tmux", "-S", join(tmp, `tmux${split}`), "-f", conf];
  const server = join(tmp, `server${split}`);
  const proc = runInTerminal([...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, org], {
    cwd: tmp,
    env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
    timeout: 120_000,
  });
  const evaluate = (form: string) =>
    Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
  const t = (...args: string[]) => Bun.spawnSync([...tmux, ...args]).stdout.toString().trim();
  const win = `(get-buffer-window "notes.org" t)`;
  const settle = () => Bun.sleep(1500);
  const start = () => evaluate(`(window-start ${win})`);

  for (let i = 0; i < 100 && evaluate(`(with-current-buffer "notes.org" (and (seq-some (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in 1 100)) t))`) !== "t"; i++) await Bun.sleep(200);
  const pane = t("display", "-p", "#{pane_id}");
  t("split-window", split, "-d");
  t("resize-pane", "-Z", "-t", pane);
  await settle();
  // Scrolled into the image, with point near the bottom of the zoomed window
  evaluate(`(with-selected-window ${win} (goto-char 25) (set-window-start nil 25) (redisplay t) (move-to-window-line -4) (redisplay t))`);
  await settle();
  const before = start();
  evaluate(`(progn (setq toy-zoom-starts nil) (add-hook 'window-scroll-functions (lambda (w s) (when (eq w ${win}) (push s toy-zoom-starts)))))`);
  const after: string[] = [];
  const drawn: string[] = [];
  for (let n = 0; n < 2; n++) {
    t("select-pane", "-t", "{next}");
    t("resize-pane", "-Z");
    await settle();
    evaluate("(setq toy-zoom-starts nil)");
    t("select-pane", "-t", pane);
    t("resize-pane", "-Z");
    await settle();
    after.push(start());
    drawn.push(evaluate("toy-zoom-starts"));
  }
  check(`back in a zoomed pane of a ${split} split, the window starts where it did`, after.every((s) => s === before), `${before} then ${after}`);
  check(`back in a zoomed pane of a ${split} split, no other start is drawn on the way`, drawn.every((d) => d === "nil"), drawn.join(", "));

  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
}

report(lines);
