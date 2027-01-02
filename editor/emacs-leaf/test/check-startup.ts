#!/usr/bin/env bun
// Checks that Emacs keeps its startup ideas and behavior, in a terminal. Run after `just tangle`.
//
// Each idea holds checks. A check names the start it runs in, the moment of startup to
// evaluate its form at, and either the printed value it expects (`is`) or the moment whose
// value of the same form it must equal (`same`). Each start runs once, for all its checks.

import { $ } from "bun";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, repo, requireCompiledInit, tmp, useCurrentBundle } from "./lib/emacs";
import { report, runChecks, type Check as AnyCheck, type Start } from "./lib/moments";

const cwd = join(tmp, "cwd");
// Has an untracked file, so magit status opens on something to discard
const dirtyRepo = join(tmp, "dirty-repo");

const starts = {
  noarg: { run: emacs, cwd, instrument: ["processes"] },
  file: { run: [...emacs, join(tmp, "file.txt")], cwd },
  org: { run: [...emacs, join(tmp, "notes.org")], cwd, instrument: ["processes"] },
  // Its buffer has a name of one character, as dired has in the home directory: ~
  short: { run: [...emacs, join(tmp, "a")], cwd },
  shell: { run: [...emacs, join(tmp, "script.sh")], cwd },
  eg: { run: [join(repo, "bin/egr")], cwd: dirtyRepo },
  egl: { run: [join(repo, "bin/eglr")], cwd: repo },
  // Loads every lsp-mode client, so apart from the others
  lsp: { run: emacs, cwd },
} satisfies Record<string, Start>;

type In = keyof typeof starts;
type Check = AnyCheck<In>;
type Idea = { idea: string; why: string; checks: Check[] };

const list = (xs: string[]) => `(${xs.join(" ")})`;
const strings = (xs: string[]) => list(xs.map((x) => JSON.stringify(x)));

// Packages that replace their builtin copy on purpose: magit requires transient 0.14, and Emacs 31.1 has 0.13
const overrides = ["transient"];
// Package modes kept over the builtin tree-sitter mode that would replace them
const keptModes = ["rust-mode", "php-mode"];

// Libraries that belong after the first frame or to first use
const deferred = [
  // centaur-tabs (with nerd-icons for its icons) loads at init, so the first frame shows the tabs
  "evil", "evil-core", "org", "org-ai", "magit", "transient",
  "projectile", "doom-modeline", "vertico", "marginalia", "consult", "corfu", "embark", "envrc",
  "editorconfig", "lsp-mode", "eglot", "flycheck", "treesit", "go-mode", "undo-tree",
  "diff-hl", "dired", "tempel", "ffap",
];

const ideas: Idea[] = [
  {
    idea: "Defer to after the first frame",
    why: "the first frame shows before what it doesn't need loads",
    checks: [
      ...deferred.map((f): Check => ({ in: "noarg", name: `init does not load ${f}`, at: "init", form: `(featurep '${f})`, is: "nil" })),
      { in: "file", name: "the file draws before evil loads", at: "first-file-draw", form: "(featurep 'evil)", is: "nil" },
    ],
  },
  {
    idea: "Spawn no process at init",
    why: "each one blocks startup",
    checks: [{ in: "noarg", name: "init spawns no process", at: "init", form: "(reverse toy-moments-processes)", is: "nil" }],
  },
  {
    idea: "Load bytecode during init",
    why: "on macOS native code loads slower than bytecode",
    checks: [
      { in: "noarg", name: "init loads init.elc", at: "init", form: "(toy-moments-init-file)", is: `"init.elc"` },
      { in: "noarg", name: "init skips native code", at: "init", form: "load-no-native", is: "t" },
      { in: "noarg", name: "native code loads after startup", at: "settled", form: "load-no-native", is: "nil" },
    ],
  },
  {
    idea: "Activate packages from one autoloads file",
    why: "reading every package descriptor takes most of a second",
    checks: [
      { in: "noarg", name: "init loads the bundle's autoloads", at: "init", form: `(toy-moments-loaded-p (expand-file-name "autoloads" toy/nix-bundle))`, is: "t" },
      { in: "noarg", name: "init does not load package.el", at: "init", form: "(featurep 'package)", is: "nil" },
      { in: "noarg", name: "most packages share one load-path folder", at: "init", form: "(length (seq-remove #'toy-moments--builtin-p load-path))", atMost: 30 },
    ],
  },
  {
    idea: "Compute at compile time",
    why: "what init.elc can carry needs no work at startup",
    checks: [
      { in: "noarg", name: "init does not load finder-inf", at: "init", form: "(featurep 'finder-inf)", is: "nil" },
      { in: "noarg", name: "init does not load leaf-keywords", at: "init", form: "(featurep 'leaf-keywords)", is: "nil" },
      { in: "noarg", name: "init does not load time.el", at: "init", form: "(featurep 'time)", is: "nil" },
    ],
  },
  {
    idea: "Prefer builtin packages",
    why: "a package copy of a builtin library costs load-path lookups and can hide what Emacs ships",
    checks: [
      { in: "noarg", name: "builtin library folders come first", at: "settled", form: "(toy-moments-load-path-front)", is: strings(overrides) },
      { in: "noarg", name: "no package shadows a builtin library", at: "settled", form: `(seq-difference (toy-moments-builtin-shadows) '${strings(overrides)})`, is: "nil" },
      { in: "noarg", name: "no package mode stands in for a builtin tree-sitter mode", at: "settled", form: `(seq-difference (toy-moments-ts-replaced-modes) '${list(keptModes)})`, is: "nil" },
      { in: "shell", name: "shell scripts open in the builtin tree-sitter mode", at: "settled", form: "major-mode", is: "bash-ts-mode" },
      { in: "shell", name: "the buffer has a tree-sitter parser", at: "settled", form: "(mapcar #'treesit-parser-language (treesit-parser-list))", is: "(bash)" },
      { in: "shell", name: "elisp-tree-sitter stays out", at: "settled", form: "(featurep 'tree-sitter)", is: "nil" },
    ],
  },
  {
    idea: "Load only the buffer's lsp-mode clients",
    why: "lsp-mode would load all of its ~150 client libraries (~0.7s)",
    checks: [
      { in: "lsp", name: "each mode that starts LSP lists its clients", at: "settled", form: "(toy-moments-lsp-unlisted-modes)", is: "nil" },
      { in: "lsp", name: "each mode lists every client library that serves it", at: "settled", form: "(toy-moments-lsp-missing-clients)", is: "nil" },
    ],
  },
  {
    idea: "Start file-dependent modes before visiting files",
    why: "envrc and editorconfig are deferred unless the command line names files, whose hooks need them",
    checks: [
      { in: "file", name: "envrc is on when the file draws", at: "first-file-draw", form: "(bound-and-true-p envrc-global-mode)", is: "t" },
      { in: "file", name: "editorconfig is on when the file draws", at: "first-file-draw", form: "(bound-and-true-p editorconfig-mode)", is: "t" },
    ],
  },
  {
    idea: "Ask only Git for version control",
    why: "every file visit otherwise probes each VC backend",
    checks: [{ in: "noarg", name: "Git is the only VC backend", at: "settled", form: "vc-handled-backends", is: "(Git)" }],
  },
  {
    idea: "Load only the org link modules in use",
    why: "the default modules load gnus and eww (122ms) and spawn openssl",
    checks: [
      { in: "org", name: "org loads only doi and info links", at: "settled", form: "org-modules", is: "(ol-doi ol-info)" },
      { in: "org", name: "org does not load gnus", at: "settled", form: "(featurep 'gnus)", is: "nil" },
      { in: "org", name: "org spawns no openssl", at: "settled", form: `(seq-filter (lambda (p) (string-search "openssl" p)) toy-moments-processes)`, is: "nil" },
    ],
  },
  {
    idea: "Load org-ai only for AI blocks",
    why: "it takes 43ms",
    checks: [{ in: "org", name: "an org file without AI blocks does not load org-ai", at: "settled", form: "(featurep 'org-ai)", is: "nil" }],
  },
  {
    idea: "Startup behavior",
    why: "the deferred setup still ends where it should",
    checks: [
      ...(["noarg", "file", "eg", "egl"] as const).flatMap((s): Check[] => [
        { in: s, name: "evil is in normal state", at: "settled", form: "(bound-and-true-p evil-state)", is: "normal" },
        { in: s, name: "tab line keeps its height after startup", at: "settled", form: "(window-tab-line-height)", same: "setup" },
      ]),
      ...(["noarg", "file", "short", "org", "eg"] as const).map((s): Check => ({
        in: s, name: "no deferred body fails", at: "settled",
        form: `(with-current-buffer (messages-buffer) (seq-filter (lambda (l) (string-match-p "toy/defer:\\\\|Error during redisplay" l)) (string-lines (buffer-string))))`, is: "nil",
      })),
      { in: "noarg", name: "opens dired", at: "settled", form: "major-mode", is: "dired-mode" },
      { in: "noarg", name: "reserves the tab line", at: "settled", form: "(window-tab-line-height)", is: "1" },
      { in: "noarg", name: "x is the blackhole delete", at: "settled", form: `(keymap-lookup evil-normal-state-map "x")`, is: "toy/null-x" },
      { in: "file", name: "visits the file", at: "settled", form: "major-mode", is: "text-mode" },
      { in: "file", name: "keeps its margins after the first frame", at: "settled", form: "(window-margins)", same: "first-file-draw" },
      { in: "file", name: "reserves the tab line", at: "settled", form: "(window-tab-line-height)", is: "1" },
      { in: "eg", name: "opens magit status", at: "settled", form: "major-mode", is: "magit-status-mode" },
      { in: "eg", name: "has no tab line", at: "settled", form: "(window-tab-line-height)", is: "0" },
      { in: "eg", name: "x discards", at: "settled", form: `(key-binding "x")`, is: "magit-discard" },
      { in: "egl", name: "opens the magit log", at: "settled", form: "major-mode", is: "magit-log-mode" },
      { in: "egl", name: "has no tab line", at: "settled", form: "(window-tab-line-height)", is: "0" },
      { in: "egl", name: "q returns to magit status", at: "settled", form: "(progn (magit-mode-bury-buffer) major-mode)", is: "magit-status-mode" },
    ],
  },
];

requireCompiledInit();
await useCurrentBundle();
mkdirSync(cwd);
await $`git init --quiet ${dirtyRepo}`;
await $`git -C ${dirtyRepo} -c user.name=test -c user.email=test@example.com commit --quiet --allow-empty --message init`;
writeFileSync(join(dirtyRepo, "untracked.txt"), "");
writeFileSync(join(tmp, "file.txt"), "");
writeFileSync(join(tmp, "a"), "");
writeFileSync(join(tmp, "notes.org"), "* Notes\n");
writeFileSync(join(tmp, "script.sh"), "#!/usr/bin/env bash\necho hi\n");

const checks = ideas.flatMap(({ idea, checks }) => checks.map((check) => ({ check, label: `${idea}: ${check.name} (${check.in})` })));
report(await runChecks(starts, checks));
