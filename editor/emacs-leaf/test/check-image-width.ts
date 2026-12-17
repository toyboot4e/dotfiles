#!/usr/bin/env bun
// Checks that an org image in the terminal takes the :width of its #+ATTR_ lines, as in a
// graphical frame with `org-image-actual-width' nil: #+ATTR_ORG first, else the first #+ATTR_
// line with a width; pixels at 9.6 to a cell, X% and fractions of the window width. The terminal
// keeps one size per image id, so each size needs an id of its own. Run after `just tangle`.

import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { deflateSync } from "node:zlib";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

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
  const signature = Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]);
  return Buffer.concat([signature, chunk("IHDR", header), chunk("IDAT", deflateSync(pixels)), chunk("IEND", Buffer.alloc(0))]);
}

writeFileSync(join(tmp, "img.png"), png(160, 80));
// Each case: the #+ATTR_ lines, and the columns they ask for, or a form of the window width
const cases: [string, string][] = [
  ["#+ATTR_HTML: :width 192px", "20"],
  ["#+attr_html: :width 48", "5"],
  ["#+ATTR_HTML: :width 50%", "(round (* (window-body-width) 0.5))"],
  ["#+ATTR_LATEX: :width 0.25\\linewidth", "(round (* (window-body-width) 0.25))"],
  ["#+ATTR_ORG: :width 96px\n#+ATTR_HTML: :width 500px", "10"],
];
const org = join(tmp, "notes.org");
writeFileSync(org, cases.map(([attrs], i) => `para ${i}\n\n${attrs}\n[[./img.png]]\n`).join("\n"));
const conf = join(tmp, "tmux.conf");
writeFileSync(conf, "set -g default-terminal tmux-256color\nset -as terminal-features \",xterm-256color:RGB\"\nset -g allow-passthrough all\nset -g status off\n");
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
const images = `(with-current-buffer "notes.org" (seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in 1 (point-max))))`;
for (let i = 0; i < 150 && evaluate(`(length ${images})`) !== String(cases.length); i++) await Bun.sleep(200);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
cases.forEach(([attrs, expected], i) => {
  const cols = evaluate(`(with-current-buffer "notes.org" (save-excursion (goto-char (point-min)) (re-search-forward "^para ${i}$") (re-search-forward "\\\\[\\\\[") (seq-some (lambda (o) (overlay-get o 'kitty-graphics-cols)) (overlays-in (point) (1+ (point))))))`);
  const want = evaluate(`(with-selected-window (get-buffer-window "notes.org" t) ${expected})`);
  check(`${attrs.replace("\n", " + ")} gives ${want} columns`, cols === want, `got ${cols}`);
});
const sizes = (evaluate(`(mapconcat (lambda (o) (format "%s:%sx%s" (overlay-get o 'kitty-graphics-id) (overlay-get o 'kitty-graphics-cols) (overlay-get o 'kitty-graphics-rows))) ${images} " ")`).match(/\d+:\d+x\d+/g) ?? []).map((size) => size.split(":"));
check(
  "a file shown at several sizes has an image id for each",
  sizes.length === cases.length && sizes.every(([id, size]) => sizes.every(([id2, size2]) => id !== id2 || size === size2)),
  JSON.stringify(sizes),
);
report(lines);
