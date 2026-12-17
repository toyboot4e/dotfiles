#!/usr/bin/env bun
// Checks that an image link put into an org buffer shows its image once the cursor is off it:
// pasted, typed, and back at the place it was deleted from; and that the cursor turns the image
// back into text, but for a scroll. And that the LaTeX of pasted text shows as images. Run after `just tangle`.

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
writeFileSync(org, "first\n\nlast\n");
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
// The text under each preview
const previews = () =>
  evaluate(`(with-current-buffer "notes.org" (mapconcat (lambda (o) (string-trim (buffer-substring-no-properties (overlay-start o) (overlay-end o)))) (seq-filter (lambda (o) (overlay-get o 'kitty-graphics)) (overlays-in (point-min) (point-max))) "|"))`).replace(/^"|"$/g, "");
const link = "[[./img.png]]";
const shows = async (expected: string) => {
  for (let i = 0; i < 25 && previews() !== expected; i++) await Bun.sleep(200);
  return previews() === expected;
};
for (let i = 0; i < 150 && evaluate("(bound-and-true-p kitty-graphics-mode)") !== "t"; i++) await Bun.sleep(200);
await Bun.sleep(1_000);

const lines: string[] = [];
const check = (name: string, ok: boolean, detail = "") => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail} previews ${JSON.stringify(previews())} in ${evaluate('(with-current-buffer "notes.org" (buffer-substring-no-properties (point-min) (point-max)))')}`);
const text = async () => (await Bun.sleep(1_000), previews() === "");
// Keep off the clipboard of whoever runs this
evaluate("(setq interprogram-cut-function nil interprogram-paste-function nil)");
evaluate(`(kill-new "${link}")`);
await keys("g", "g", "j", "p");
check("a pasted link is text under the cursor", await text());
await keys("k");
check("a pasted link shows its image once the cursor is off it", await shows(link));
await keys("j");
check("an image turns into text when the cursor enters it", await text());
await keys("j");
check("it turns back into an image when the cursor leaves it", await shows(link));
await keys("k", "d", "d");
check("a deleted link takes its preview along", await text());
await keys("P", "j");
check("a link pasted where one was deleted shows its image", await shows(link));
await keys("k", "d", "d", "u", "G");
check("a link that undo brings back shows its image", await shows(link));
// A motion that passes for a scroll command, as the buffer is too short to scroll
evaluate("(progn (setq scroll-preserve-screen-position nil) (put 'evil-goto-line 'scroll-command t) t)");
await keys("2", "G");
evaluate("(put 'evil-goto-line 'scroll-command nil)");
await Bun.sleep(500);
check("a scroll onto an image leaves it", await shows(link));
await keys("l");
check("the next command on it shows the text", await text());
await keys("d", "d", "G", "o", link, "Left", "Left");
check("a link being typed stays text", await text());
await keys("Escape", "k");
check("it shows its image after that", await shows(link));
// LaTeX, which org-fragtog previews only once the cursor leaves it
evaluate(String.raw`(kill-new "an $x^2$ and \\(y_1\\) in text")`);
await keys("g", "g", "j", "p");
const latex = "$x^2$|\\\\(y_1\\\\)";
const fragments = async (expected: string) => {
  for (let i = 0; i < 75 && previews().replace(`${link}`, "").replace(/^\||\|$/g, "") !== expected; i++) await Bun.sleep(200);
  return previews().replace(`${link}`, "").replace(/^\||\|$/g, "") === expected;
};
check("the LaTeX of pasted text shows as images", await fragments(latex));
await keys("d", "d");
check("deleted LaTeX takes its previews along", await fragments(""));
await keys("u", "G");
check("the LaTeX that undo brings back shows as images", await fragments(latex));
await keys("g", "g");
evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (goto-char (point-min)) (search-forward "an $") (beginning-of-line) (put 'evil-find-char 'scroll-command t))`);
await keys("f", "$");
evaluate("(put 'evil-find-char 'scroll-command nil)");
await Bun.sleep(500);
check("a scroll onto LaTeX leaves its image", await fragments(latex));
await keys("l");
check("the next command on it shows the LaTeX", await fragments("\\\\(y_1\\\\)"));
const onLatex = evaluate(`(with-current-buffer "notes.org" (buffer-substring-no-properties (line-beginning-position) (point)))`);
check("and leaves the cursor where it moved", onLatex.endsWith('an $"'), onLatex);
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "Error\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
lines.push(errors === '""' ? "PASS no error" : `FAIL no error: ${errors}`);
report(lines);
