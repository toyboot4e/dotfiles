#!/usr/bin/env bun
// Checks that terminal Emacs shows an org file's image inside tmux, as Ghostty would: Emacs
// runs in a tmux server of its own, with `allow-passthrough' as tool/tmux/tmux.conf sets it,
// and a headless xterm.js plays the terminal outside tmux. Run after `just tangle`.

import { $ } from "bun";
import { readFileSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { deflateSync } from "node:zlib";
import { dir, emacs, repo, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";
import { Screen } from "./lib/screen";

const tmuxConf = readFileSync(join(repo, "tool/tmux/tmux.conf"), "utf8");
const passthrough = tmuxConf.match(/^set(?:-option)? -g allow-passthrough (\w+)/m)?.[1];

// A 160x96 gradient, so the image is 20x6 cells at the default cell size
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

writeFileSync(join(tmp, "img.png"), png(160, 96));
const org = join(tmp, "notes.org");
// The cursor starts on the first line, and an image that it is on shows as text
writeFileSync(org, `first\n[[./img.png]]\n${Array.from({ length: 60 }, (_, i) => `line ${i}`).join("\n")}\n`);

// Unicode placeholders encode the image id in the color, which tmux must pass on as it is
const conf = join(tmp, "tmux.conf");
writeFileSync(
  conf,
  `set -g default-terminal tmux-256color
set -as terminal-features ",xterm-256color:RGB"
set -g allow-passthrough ${passthrough ?? "off"}
set -g focus-events on
set -sg escape-time 20
set -g status off
`,
);

requireCompiledInit();
await useCurrentBundle();
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", conf];
const server = join(tmp, "server");
// A nested tmux refuses to start
delete process.env.TMUX;
delete process.env.TMUX_PANE;

// What Ghostty keeps of the Kitty graphics commands it gets: sending an image again drops
// its placements
const images = new Set<number>();
const placed = new Set<number>();
let pending = "";
function graphics(text: string) {
  pending += text;
  let match: RegExpExecArray | null;
  const command = /\x1b_G([^;\x1b]*)/g;
  let last = 0;
  while ((match = command.exec(pending))) {
    last = command.lastIndex;
    const keys = Object.fromEntries(match[1].split(",").map((kv) => kv.split("=") as [string, string]));
    const id = Number(keys.i);
    if (keys.a === "t" || keys.a === "T") {
      images.add(id);
      placed.delete(id);
    } else if (keys.a === "p" && keys.U === "1" && images.has(id)) placed.add(id);
    else if (keys.a === "d" && keys.d === "I") {
      images.delete(id);
      placed.delete(id);
    }
  }
  pending = pending.slice(Math.max(last, pending.length - 64));
}

const screen = new Screen((data) => proc.terminal?.write(data));
let parsed = Promise.resolve();
const decoder = new TextDecoder();
const proc = runInTerminal(
  [...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, org],
  {
    cwd: tmp,
    env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
    onData: (chunk) => {
      const copy = chunk.slice();
      graphics(decoder.decode(copy, { stream: true }));
      parsed = parsed.then(() => screen.write(copy));
    },
  },
);
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});

// undefined for nil too
const evaluate = (form: string) => {
  const r = Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 5_000 });
  const value = r.exitCode === 0 ? r.stdout.toString().trim() : undefined;
  return value === "nil" ? undefined : value;
};
const inWindow = (form: string) => evaluate(`(with-selected-window (get-buffer-window "notes.org" t) ${form})`);

const until = async <T>(get: () => T | undefined, ms: number): Promise<T | undefined> => {
  for (const end = Date.now() + ms; ; await Bun.sleep(100)) {
    await parsed;
    const value = get();
    if (value !== undefined || Date.now() > end) return value;
  }
};

// The rows of the image on screen, with the image row that each shows
const imageRows = () => {
  const rows = screen.placeholderRows();
  return rows.length > 0 ? rows : undefined;
};

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);

check("tmux.conf passes kitty graphics through", passthrough === "on" || passthrough === "all", `allow-passthrough ${passthrough}`);

const height = Number(await until(() => evaluate(`(with-current-buffer "notes.org" (seq-some (lambda (o) (overlay-get o 'kitty-graphics-rows)) (overlays-in (point-min) (point-max))))`), 30_000));
const marks = (evaluate("(append kitty-graphics--diacritics nil)") ?? "").replace(/[()]/g, "").split(" ").map(Number);
const rowOf = (mark: number | undefined) => marks.indexOf(mark ?? -1);

const shown = await until(() => {
  const rows = imageRows();
  return rows && rows.length >= height && images.has(rows[0].id) && placed.has(rows[0].id) ? rows : undefined;
}, 15_000);
const rows = shown ?? imageRows() ?? [];
check("org previews the image", height > 0, "no image overlay");
check("the terminal holds the image and its placement", shown !== undefined, `cells of ${[...new Set(rows.map((r) => r.id))]}, images ${[...images]}, placed ${[...placed]}`);
check(
  "Emacs draws every row of the image in order",
  rows.length === height && rows.every((r, i) => rowOf(r.marks[0]) === i && r.row === rows[0].row + i),
  JSON.stringify(rows.map((r) => [r.row, rowOf(r.marks[0])])),
);

inWindow("(progn (goto-char (point-min)) (forward-line 1) (set-window-start nil (point)) (scroll-up 1) (redisplay t))");
// The image starts the window, below the tab line, where the first line was
const top = rows[0]?.row - 1;
const scrolled = await until(() => {
  const now = imageRows();
  return now && now[0].row === top && rowOf(now[0].marks[0]) === 1 ? now : undefined;
}, 5_000);
check(
  "scrolling one row starts the window at the image's second row",
  scrolled !== undefined && scrolled.length === height - 1,
  JSON.stringify((imageRows() ?? []).map((r) => [r.row, rowOf(r.marks[0])])),
);

// Errors in hooks and redisplay are only logged
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "signaled" l)) (string-lines (buffer-string))) "; "))`);
check("kitty-graphics and init.org signal no error", !/kitty-graphics|toy\//.test(errors ?? ""), errors ?? "");
screen.dispose();
report(lines);
