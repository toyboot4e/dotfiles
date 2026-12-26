#!/usr/bin/env bun
// Checks that terminal Emacs plays the videos an org file links to inside tmux, as Ghostty would
// show them: a headless xterm.js plays the terminal outside tmux, and this reads each frame from
// the shared memory that mpv leaves it in. Run after `just tangle`.

import { $ } from "bun";
import { dlopen, FFIType, toArrayBuffer } from "bun:ffi";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";
import { Screen } from "./lib/screen";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

const { symbols: libc } = dlopen(process.platform === "darwin" ? "libSystem.B.dylib" : "libc.so.6", {
  shm_open: { args: [FFIType.cstring, FFIType.i32, FFIType.u32], returns: FFIType.i32 },
  shm_unlink: { args: [FFIType.cstring], returns: FFIType.i32 },
  mmap: { args: [FFIType.ptr, FFIType.u64, FFIType.i32, FFIType.i32, FFIType.i32, FFIType.i64], returns: FFIType.ptr },
  munmap: { args: [FFIType.ptr, FFIType.u64], returns: FFIType.i32 },
  close: { args: [FFIType.i32], returns: FFIType.i32 },
});

// The color in the middle of a frame, which is then deleted, as a terminal does
function readFrame(name: string, width: number, height: number): string {
  const path = Buffer.from(`${name}\0`);
  const fd = libc.shm_open(path, 0, 0);
  if (fd < 0) return "missing";
  const size = width * height * 3;
  const address = libc.mmap(null, size, 1, 1, fd, 0);
  const at = (Math.floor(height / 2) * width + Math.floor(width / 2)) * 3;
  const [r, , b] = address ? new Uint8Array(toArrayBuffer(address, 0, size)).slice(at, at + 3) : [0, 0, 0];
  if (address) libc.munmap(address, size);
  libc.close(fd);
  libc.shm_unlink(path);
  return r > 200 && b < 50 ? "red" : b > 200 && r < 50 ? "blue" : `${r},${b}`;
}

// What Ghostty keeps of the Kitty graphics commands it gets: sending an image again drops its
// placements
type Frame = { id: number; color: string; width: number; height: number };
const frames: Frame[] = [];
const images = new Set<number>();
const placed = new Map<number, string>();
const strays: string[] = [];
let pending = "";
function graphics(text: string) {
  pending += text;
  const command = /\x1b_G([^;\x1b]*)(?:;([^\x1b]*))?\x1b\\/g;
  let last = 0;
  for (let match = command.exec(pending); match; match = command.exec(pending)) {
    last = command.lastIndex;
    const keys = Object.fromEntries(match[1].split(",").map((kv) => kv.split("=") as [string, string]));
    const id = Number(keys.i);
    if (keys.a === "t") {
      images.add(id);
      placed.delete(id);
      // The frames of a GIF that loops come in files
      if (keys.t === "s") {
        const [width, height] = [Number(keys.s), Number(keys.v)];
        frames.push({ id, color: readFrame(atob(match[2]), width, height), width, height });
      }
    } else if (keys.a === "p" && keys.U === "1" && images.has(id)) placed.set(id, `${keys.c}x${keys.r}`);
    else if (keys.a === "d" && keys.d === "I") {
      images.delete(id);
      placed.delete(id);
    } else if ((keys.a === "d" && !keys.d) || keys.a === "T") strays.push(match[1]);
  }
  pending = pending.slice(last);
}

// Red, then blue
$.cwd(tmp);
mkdirSync(join(tmp, "videos"));
await $`ffmpeg -loglevel error -f lavfi -i color=red:s=320x160:d=2 -f lavfi -i color=blue:s=320x160:d=60 -filter_complex [0][1]concat=n=2 -pix_fmt yuv420p videos/clip.mp4`;
await $`ffmpeg -loglevel error -f lavfi -i color=red:s=320x160:d=1 -pix_fmt yuv420p short.mp4`;
await $`magick -size 320x160 -delay 20 xc:red xc:blue once.gif`;
const org = join(tmp, "notes.org");
const text = "first\n[[./videos/clip.mp4]]\nsecond\n[[./once.gif]]\nthird\n[[./short.mp4]]\nlast\n";
writeFileSync(org, text);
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
const tmux = ["tmux", "-S", join(tmp, "tmux"), "-f", conf];
const server = join(tmp, "server");
const screen = new Screen((data) => proc.terminal?.write(data));
let parsed = Promise.resolve();
const decoder = new TextDecoder();
const proc = runInTerminal([...tmux, "new-session", ...emacs, "--eval", `(progn (setq server-name ${JSON.stringify(server)}) (server-start))`, org], {
  cwd: tmp,
  env: { COLORTERM: "truecolor", KITTY_WINDOW_ID: "1" },
  timeout: 170_000,
  onData: (chunk) => {
    const copy = chunk.slice();
    graphics(decoder.decode(copy, { stream: true }));
    parsed = parsed.then(() => screen.write(copy));
  },
});
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc.kill();
});

const evaluate = (form: string) =>
  Bun.spawnSync(["emacsclient", "-s", server, "--eval", form], { stdio: ["ignore", "pipe", "ignore"], timeout: 10_000 }).stdout.toString().trim();
const until = async (get: () => boolean, ms = 10_000): Promise<boolean> => {
  for (const end = Date.now() + ms; ; await Bun.sleep(50)) {
    await parsed;
    if (get()) return true;
    if (Date.now() > end) return false;
  }
};
const type = async (keys: string) => {
  for (const key of keys) {
    proc.terminal?.write(key);
    await Bun.sleep(60);
  }
};
const goTo = async (line: number) => {
  evaluate(`(with-selected-window (get-buffer-window "notes.org" t) (goto-char (point-min)) (forward-line ${line - 1}))`);
  await type("l");
};
const players = () => Number(evaluate(`(seq-count (lambda (p) (string-prefix-p "kitty-graphics-mpv" (process-name p))) (process-list))`));
const shownIds = () => [...new Set(screen.placeholderRows().map((row) => row.id))];
const lastFrame = () => frames.at(-1);
const shows = (color: string) => () => {
  const frame = lastFrame();
  return frame?.color === color && placed.has(frame.id) && shownIds().includes(frame.id);
};

const lines: string[] = [];
const check = (name: string, ok: boolean, detail: unknown = "") => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${JSON.stringify(detail)}`);
const state = () => ({ frames: frames.length, last: lastFrame(), shown: shownIds(), placed: [...placed], messages: evaluate(`(with-current-buffer "*Messages*" (buffer-substring (max 1 (- (point-max) 500)) (point-max)))`) });

check("the stills show", await until(() => screen.lines().filter((line) => line.includes("► mp4")).length === 2, 40_000), screen.lines());
const still = shownIds()[0];

await goTo(2);
check("the link at the cursor is text", await until(() => screen.shows("clip.mp4")), screen.lines());
await type(" op");
check("the link at the cursor plays over its still", await until(shows("red")), state());
const video = lastFrame()?.id ?? 0;
check("the frames keep the proportions of the video", lastFrame()?.width === 2 * (lastFrame()?.height ?? 0), lastFrame());
check("the next frames replace the first", await until(shows("blue")), state());
check("all frames are one image", new Set(frames.map((frame) => frame.id)).size === 1, state());
check("most frames reach the terminal", frames.filter((frame) => frame.color === "missing").length <= frames.length / 10, frames.map((frame) => frame.color));
await type("h");
check("the cursor on a video that plays leaves it", shownIds().includes(video), state());
check("the file is as it was", evaluate(`(with-current-buffer "notes.org" (list (buffer-modified-p) (equal (buffer-string) ${JSON.stringify(text)})))`) === "(nil t)");

await type(" op");
await Bun.sleep(500);
const paused = frames.length;
await Bun.sleep(700);
check("the same key pauses it", frames.length === paused, frames.length - paused);
check("a paused video has the badge", await until(() => screen.lines().filter((line) => line.includes("► mp4")).length === 2), screen.lines());
// Emacs sends images again only when its tmux window was switched away
Bun.spawnSync([...tmux, "new-window", "-n", "away", "sleep 60"]);
await Bun.sleep(500);
images.clear();
placed.clear();
Bun.spawnSync([...tmux, "kill-window", "-t", "away"]);
check("a paused video that the terminal lost comes back", (await until(() => frames.length > paused && placed.has(video))) && lastFrame()?.color === "blue", state());
await type(" op");
const resumed = frames.length;
check("the same key resumes it", await until(() => frames.length > resumed + 5), state());

evaluate("(kitty-graphics-stop-video)");
check("the still comes back once stopped", await until(() => shownIds()[0] === still && placed.has(still)), { still, ...state() });
check("the frames leave the terminal", !images.has(video), [...images]);
check("mpv stops", players() === 0, players());

await goTo(4);
await type(" op");
const before = frames.length;
check("a GIF loops", await until(() => {
  const colors = frames.slice(before).map((frame) => frame.color).join(" ");
  return /red.*blue.*red.*blue/.test(colors);
}), state());
await goTo(6);
await type(" op");
check("another video takes over", (await until(() => lastFrame()?.id !== video && players() === 2, 3_000)) || players() === 0, players());
check("a video that ends leaves its still", await until(() => players() === 0 && evaluate(`(with-current-buffer "notes.org" (seq-some (lambda (o) (overlay-get o 'kitty-graphics-playing)) (overlays-in 1 (point-max))))`) === "nil"), state());

await goTo(2);
await type(" op");
await until(() => players() === 2);
evaluate(`(kill-buffer "notes.org")`);
check("mpv stops with the buffer", await until(() => players() === 0), players());

const find = (file: string) => evaluate(`(run-at-time 0 nil (lambda () (with-selected-frame (car (seq-filter (lambda (f) (frame-parameter f 'tty)) (frame-list))) (find-file ${JSON.stringify(join(tmp, file))}))))`);
const aligned = () => {
  const starts = screen.lines().map((line) => line.search(/\u{10eeee}/u)).filter((column) => column >= 0);
  return starts.length > 1 && starts[0] > 5 && new Set(starts).size === 1;
};
await $`magick -size 320x160 xc:red photo.jpg`;
find("photo.jpg");
check("an image file shows in the middle", await until(aligned), screen.lines());
const opened = frames.length;
find("videos/clip.mp4");
check("a video file plays", (await until(() => frames.length > opened && shows("red")())) && aligned(), state());
check("its buffer cannot overwrite it", evaluate(`(with-current-buffer "clip.mp4" (list (buffer-file-name) buffer-read-only (buffer-modified-p)))`) === "(nil t nil)");
await type("p");
await Bun.sleep(400);
const held = frames.length;
await Bun.sleep(400);
check("p pauses it", frames.length === held && players() === 2, frames.length - held);
evaluate("(split-window-right)");
await type("p");
check("p resumes it in a narrower window", await until(() => frames.length > held + 5), state());
evaluate("(delete-other-windows)");
await type("q");
check("q closes it", await until(() => players() === 0 && evaluate(`(get-buffer "clip.mp4")`) === "nil"), state());

evaluate(`(progn (dired ${JSON.stringify(join(tmp, "videos"))}) (dired-goto-file ${JSON.stringify(join(tmp, "videos/clip.mp4"))}))`);
const listed = frames.length;
evaluate(`(with-selected-window (get-buffer-window (dired-noselect ${JSON.stringify(join(tmp, "videos"))}) t) (dired-find-file))`);
check("dired plays a video", (await until(() => frames.length > listed && shows("red")())), state());
evaluate(`(with-current-buffer (seq-find (lambda (b) (string-prefix-p "*kitty-preview" (buffer-name b))) (buffer-list)) (kitty-graphics--preview-quit))`);
check("q ends it", await until(() => players() === 0 && shownIds().length === 0), state());

check("mpv deletes and places no images of its own", strays.length === 0, strays);
const errors = evaluate(`(with-current-buffer "*Messages*" (string-join (seq-filter (lambda (l) (string-match-p "rror\\|signaled" l)) (string-lines (buffer-string))) "; "))`);
check("no error", errors === '""', errors);
report(lines);
