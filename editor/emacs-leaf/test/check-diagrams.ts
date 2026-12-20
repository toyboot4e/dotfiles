#!/usr/bin/env bun
// Checks that an em session renders diagrams: the Mermaid block of a Markdown file shows as an
// image, and ob-mermaid runs through merman. An em daemon takes the environment of the terminal it
// adopts, so it starts as bin/em starts one. Run after `just tangle`.

import { existsSync, mkdirSync, mkdtempSync, renameSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { dir, requireCompiledInit, runInTerminal, tmp, useCurrentBundle } from "./lib/emacs";
import { report } from "./lib/moments";

requireCompiledInit();
await useCurrentBundle();
delete process.env.TMUX;
delete process.env.TMUX_PANE;

// Unix socket paths are short, and the test directory is deep
const run = mkdtempSync("/tmp/emacs-diagrams-");
const sockets = join(run, "emacs");
mkdirSync(sockets, { mode: 0o700 });
const env = { ...process.env, XDG_RUNTIME_DIR: run };
const tmux = ["tmux", "-S", join(run, "tmux"), "-f", join(run, "tmux.conf")];
writeFileSync(join(run, "tmux.conf"), "set -g allow-passthrough all\nset -g status off\n");
let pid = 0;
let proc: ReturnType<typeof runInTerminal> | undefined;
process.on("exit", () => {
  Bun.spawnSync([...tmux, "kill-server"]);
  proc?.kill();
  if (pid) {
    try {
      process.kill(pid, "SIGKILL");
    } catch {}
  }
  rmSync(run, { recursive: true, force: true });
});

const until = async <T>(get: () => T | undefined, ms: number): Promise<T | undefined> => {
  for (const end = Date.now() + ms; ; await Bun.sleep(200)) {
    const value = get();
    if (value !== undefined || Date.now() > end) return value;
  }
};

// A node of its own, so that no image from an earlier run is at hand
const node = `N${Math.random().toString(36).slice(2, 10)}`;
const cwd = join(tmp, "cwd");
mkdirSync(cwd);
writeFileSync(join(cwd, "notes.md"), `# Notes\n\n\`\`\`mermaid\ngraph LR\n  A --> ${node}\n\`\`\`\n\nafter\n`);
writeFileSync(join(cwd, "notes.org"), `* Notes\n\n#+begin_src mermaid :file out.png\ngraph LR\n  B --> ${node}\n#+end_src\n`);

// The daemon, as bin/em starts one: it renames its socket to ep-pool-ID once it idles
const id = Math.random().toString(36).slice(2, 10);
writeFileSync(join(sockets, `ep-${id}.stamp`), "");
await Bun.spawn(["emacs", `--bg-daemon=ep-starting-${id}`, "--init-directory", dir, "-l", join(dir, "ep.el")], {
  cwd,
  env,
  stdio: ["ignore", "ignore", "ignore"],
}).exited;
pid = Number(Bun.spawnSync(["pgrep", "-f", `ep-starting-${id} --init-directory`]).stdout.toString().trim());
const pool = join(sockets, `ep-pool-${id}`);
const socket = join(sockets, `ep-used-${id}`);
const evaluate = (form: string) => {
  const r = Bun.spawnSync(["emacsclient", "-s", existsSync(socket) ? socket : pool, "--eval", form], {
    stdio: ["ignore", "pipe", "ignore"],
    timeout: 10_000,
  });
  const value = r.exitCode === 0 ? r.stdout.toString().trim() : undefined;
  return value === "nil" ? undefined : value;
};
const lines: string[] = [];
const check = (name: string, ok: boolean, detail: string) => lines.push(ok ? `PASS ${name}` : `FAIL ${name}: ${detail}`);
const idle = await until(() => (existsSync(pool) && evaluate("(and (null toy/deferred) (not toy/deferred--running))") ? true : undefined), 180_000);
if (!idle) {
  check("the daemon idles in the pool", false, "it never did");
  report(lines);
}
renameSync(pool, socket);

proc = runInTerminal([...tmux, "new-session", "emacsclient", "-t", "-s", socket, join(cwd, "notes.md")], {
  cwd,
  env: { ...env, COLORTERM: "truecolor", KITTY_WINDOW_ID: "1", PWD: cwd },
  timeout: 180_000,
});

const messages = () => evaluate(`(with-current-buffer "*Messages*" (buffer-substring-no-properties (max 1 (- (point-max) 600)) (point-max)))`) ?? "";
const shown = await until(
  () => evaluate(`(with-current-buffer "notes.md" (seq-some (lambda (o) (overlay-get o 'mermaid-inline)) (overlays-in (point-min) (point-max))))`),
  90_000,
);
check("the Mermaid block of a Markdown file shows as an image", shown !== undefined, messages());

const keys = async (...names: string[]) => {
  for (const name of names) {
    Bun.spawnSync([...tmux, "send-keys", name]);
    await Bun.sleep(500);
  }
};
const diagrams = () => evaluate(`(with-current-buffer "notes.md" (length (seq-filter (lambda (o) (overlay-get o 'mermaid-inline)) (overlays-in (point-min) (point-max)))))`);
// A motion that passes for a scroll command, as the buffer is too short to scroll
evaluate("(progn (setq scroll-preserve-screen-position nil) (put 'evil-goto-line 'scroll-command t))");
await keys("4", "G");
check("a scroll onto a diagram leaves its image", diagrams() === "1", `${diagrams()} images`);
evaluate("(put 'evil-goto-line 'scroll-command nil)");
await keys("l");
check("the next command on it shows the code", diagrams() === "0", `${diagrams()} images`);
await keys("G");
check(
  "leaving it shows the image again",
  (await until(() => (diagrams() === "1" ? true : undefined), 60_000)) === true,
  `${diagrams()} images`,
);

// New blocks: pasted below the first one, and typed
const blocks = async (count: string) => (await until(() => (diagrams() === count ? true : undefined), 60_000)) === true;
evaluate("(setq interprogram-cut-function nil interprogram-paste-function nil)");
evaluate(`(kill-new "\\n\`\`\`mermaid\\ngraph LR\\n  P --> ${node}\\n\`\`\`\\n\\nend\\n")`);
await keys("G", "p", "g", "g");
check("a pasted block shows as an image", await blocks("2"), `${diagrams()} images`);
await keys("u");
check("undoing that takes the image along", await blocks("1"), `${diagrams()} images`);
// Else Enter accepts a completion
evaluate('(with-current-buffer "notes.md" (corfu-mode -1))');
await keys("G", "o");
for (const line of ["```mermaid", "graph LR", `T --> ${node}`, "```"]) {
  Bun.spawnSync([...tmux, "send-keys", "-l", line]);
  await keys("Enter");
}
check("a typed block shows as an image once the cursor is off it", await blocks("2"), `${diagrams()} images in ${evaluate('(with-current-buffer "notes.md" (buffer-substring-no-properties (point-min) (point-max)))')}`);
await keys("Escape");

const ran = evaluate(`(with-current-buffer (find-file-noselect ${JSON.stringify(join(cwd, "notes.org"))})
  (goto-char (point-min)) (search-forward "${node}")
  (let ((org-confirm-babel-evaluate nil))
    (condition-case e (progn (org-babel-execute-src-block) "ok") (error (format "%S" e)))))`);
const made = await until(() => (existsSync(join(cwd, "out.png")) ? true : undefined), 60_000);
check("ob-mermaid renders its block", ran === '"ok"' && made === true, `${ran}: ${messages()}`);

report(lines);
