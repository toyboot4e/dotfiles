#!/usr/bin/env bun
// Checks that Emacs keeps its startup ideas and behavior, in a terminal. Run after `just tangle`.
//
// Each idea holds checks. A check names the start it runs in, the moment of startup to
// evaluate its form at, and either the printed value it expects (`is`) or the moment whose
// value of the same form it must equal (`same`). Each start runs once, for all its checks.

import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { emacs, probe, repo, requireCompiledInit, tmp, type Eval, type Moment, type Result, type Start } from "./probe";

const cwd = join(tmp, "cwd");

const starts = {
  noarg: { run: emacs, cwd, instrument: ["processes"] },
  file: { run: [...emacs, join(tmp, "file.txt")], cwd },
  org: { run: [...emacs, join(tmp, "notes.org")], cwd, instrument: ["processes"] },
  shell: { run: [...emacs, join(tmp, "script.sh")], cwd },
  eg: { run: [join(repo, "bin/eg")], cwd: repo },
  egl: { run: [join(repo, "bin/egl")], cwd: repo },
} satisfies Record<string, Start>;

type In = keyof typeof starts;
type Check = { in: In; name: string; at: Moment; form: string } & ({ is: string } | { same: Moment });
type Idea = { idea: string; why: string; checks: Check[] };

const list = (xs: string[]) => `(${xs.join(" ")})`;
const strings = (xs: string[]) => list(xs.map((x) => JSON.stringify(x)));

// Packages that replace their builtin copy on purpose
const overrides: string[] = [];
// Package modes kept over the builtin tree-sitter mode that would replace them
const keptModes = ["rust-mode", "php-mode"];

// Libraries that belong after the first frame or to first use
const deferred = [
  "evil", "evil-core", "org", "org-ai", "magit", "transient", "nerd-icons", "centaur-tabs",
  "projectile", "doom-modeline", "vertico", "marginalia", "consult", "corfu", "embark", "envrc",
  "editorconfig", "lsp-mode", "eglot", "flycheck", "treesit", "go-mode", "hydra", "undo-tree",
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
    checks: [{ in: "noarg", name: "init spawns no process", at: "init", form: "(reverse toy-probe-processes)", is: "nil" }],
  },
  {
    idea: "Load bytecode during init",
    why: "on macOS native code loads slower than bytecode",
    checks: [
      { in: "noarg", name: "init loads init.elc", at: "init", form: "(toy-probe-init-file)", is: `"init.elc"` },
      { in: "noarg", name: "init skips native code", at: "init", form: "load-no-native", is: "t" },
      { in: "noarg", name: "native code loads after startup", at: "settled", form: "load-no-native", is: "nil" },
    ],
  },
  {
    idea: "Activate packages from one autoloads file",
    why: "reading every package descriptor takes most of a second",
    checks: [{ in: "noarg", name: "init does not load package.el", at: "init", form: "(featurep 'package)", is: "nil" }],
  },
  {
    idea: "Compute at compile time",
    why: "what init.elc can carry needs no work at startup",
    checks: [
      { in: "noarg", name: "init does not load finder-inf", at: "init", form: "(featurep 'finder-inf)", is: "nil" },
      { in: "noarg", name: "init does not load leaf-keywords", at: "init", form: "(featurep 'leaf-keywords)", is: "nil" },
      { in: "noarg", name: "the startup message does not load time.el", at: "init", form: "(featurep 'time)", is: "nil" },
    ],
  },
  {
    idea: "Prefer builtin packages",
    why: "a package copy of a builtin library costs load-path lookups and can hide what Emacs ships",
    checks: [
      { in: "noarg", name: "builtin library folders come first", at: "settled", form: "(toy-probe-load-path-front)", is: strings(overrides) === "()" ? "nil" : strings(overrides) },
      { in: "noarg", name: "no package shadows a builtin library", at: "settled", form: `(seq-difference (toy-probe-builtin-shadows) '${strings(overrides)})`, is: "nil" },
      { in: "noarg", name: "no package mode stands in for a builtin tree-sitter mode", at: "settled", form: `(seq-difference (toy-probe-ts-replaced-modes) '${list(keptModes)})`, is: "nil" },
      { in: "shell", name: "shell scripts open in the builtin tree-sitter mode", at: "settled", form: "major-mode", is: "bash-ts-mode" },
      { in: "shell", name: "the buffer has a tree-sitter parser", at: "settled", form: "(mapcar #'treesit-parser-language (treesit-parser-list))", is: "(bash)" },
      { in: "shell", name: "elisp-tree-sitter stays out", at: "settled", form: "(featurep 'tree-sitter)", is: "nil" },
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
      { in: "org", name: "org spawns no openssl", at: "settled", form: `(seq-filter (lambda (p) (string-search "openssl" p)) toy-probe-processes)`, is: "nil" },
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

function verdict(label: string, check: Check, results: Map<string, Result>, id: string): string {
  const describe = (r: Result | undefined, at: Moment) =>
    r === undefined ? `${at} never came` : r.error !== undefined ? `error: ${r.error}` : r.value!;
  const actual = results.get(id);
  if (actual?.value === undefined) return `FAIL ${label}: ${describe(actual, check.at)}`;
  if ("is" in check) return actual.value === check.is ? `PASS ${label}` : `FAIL ${label}: ${actual.value}`;
  const other = results.get(`${id}@`);
  return other?.value === actual.value
    ? `PASS ${label}`
    : `FAIL ${label}: ${describe(other, check.same)} at ${check.same}, ${actual.value} at ${check.at}`;
}

requireCompiledInit();
mkdirSync(cwd);
writeFileSync(join(tmp, "file.txt"), "");
writeFileSync(join(tmp, "notes.org"), "* Notes\n");
writeFileSync(join(tmp, "script.sh"), "#!/usr/bin/env bash\necho hi\n");

const checks = ideas.flatMap(({ idea, checks }) =>
  checks.map((check, i) => ({ check, id: `${idea}/${i}`, label: `${idea}: ${check.name} (${check.in})` })));
const lines: string[] = [];
for (const [name, start] of Object.entries(starts) as [In, Start][]) {
  const mine = checks.filter(({ check }) => check.in === name);
  const evals = mine.flatMap(({ check, id }): Eval[] => [
    { id, at: check.at, form: check.form },
    ...("same" in check ? [{ id: `${id}@`, at: check.same, form: check.form }] : []),
  ]);
  const results = await probe(start, evals);
  if (results === undefined) lines.push(`FAIL ${name}: no result (Emacs failed or hung)`);
  else for (const { check, id, label } of mine) lines.push(verdict(label, check, results, id));
}

for (const line of lines) if (!line.startsWith("PASS")) console.log(line);
const failed = lines.filter((l) => l.startsWith("FAIL")).length;
console.log(`${lines.length - failed} passed, ${failed} failed`);
process.exit(failed > 0 ? 1 : 0);
