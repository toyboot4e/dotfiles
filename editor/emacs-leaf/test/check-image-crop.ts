#!/usr/bin/env bun
// Checks that an image wider than its window is cropped at the edge, while the lines of text
// still wrap: in a window split in two, and whole again after that. Run after `just tangle`.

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
const org = join(tmp, "notes.org");
writeFileSync(org, `first\n\n#+ATTR_ORG: :width 576px\n[[./img.png]]\n\n* Heading\n\n- [[./img.png]]\n\n${"word ".repeat(30)}\n`);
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
const images = `(seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in (point-min) (point-max)))`;
const inNotes = (form: string) => evaluate(`(with-selected-window (get-buffer-window "notes.org" t) ${form})`);
for (let i = 0; i < 150 && inNotes(`(length ${images})`) !== "2"; i++) await Bun.sleep(200);

// For each image, in order: its rows, the screen lines it takes, its columns and those shown
type Image = { rows: number; lines: number; cols: number; shown: number };
const measure = (): Image[] => {
  evaluate("(redisplay t)");
  const out = inNotes(`(mapconcat (lambda (o) (format "%s %s %s %s" (overlay-get o 'kitty-graphics-rows) (1- (count-screen-lines (overlay-start o) (save-excursion (goto-char (overlay-end o)) (forward-line 1) (point)))) (overlay-get o 'kitty-graphics-cols) (seq-count (lambda (c) (= c #x10eeee)) (car (string-lines (get-char-property (overlay-start o) 'display)))))) (seq-sort-by #'overlay-start #'< ${images}) "|")`);
  return out.replace(/"/g, "").split("|").map((image) => {
    const [rows, lines, cols, shown] = image.split(" ").map(Number);
    return { rows, lines, cols, shown };
  });
};
const textLines = () => Number(inNotes(`(save-excursion (goto-char (point-max)) (forward-line -1) (count-screen-lines (point) (point-max)))`));

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: unknown) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${JSON.stringify(detail)}`);
const unwrapped = (all: Image[]) => all.length === 2 && all.every((i) => i.lines === i.rows);
const whole = measure();
check("images fit a wide window whole", unwrapped(whole) && whole.every((i) => i.shown === i.cols), whole);
inNotes("(progn (split-window-right) t)");
const split = measure();
check("images are cropped, not wrapped, in a narrow window", unwrapped(split) && split[0].shown < split[0].cols && split[0].shown > 20, split);
check("text still wraps there", textLines() > 3, textLines());
inNotes("(progn (delete-other-windows) t)");
const back = measure();
check("images are whole again in a wide window", JSON.stringify(back) === JSON.stringify(whole), back);
inNotes("(progn (split-window-right) (org-link-preview-region nil t (point-min) (point-max)) (kitty-graphics-remove-images) (org-link-preview-region nil nil (point-min) (point-max)) t)");
const opened = measure();
check("images previewed in a narrow window are cropped too", unwrapped(opened) && opened[0].shown < opened[0].cols, opened);
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "Error\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
check("no error", errors === '""', errors);
report(lines);
