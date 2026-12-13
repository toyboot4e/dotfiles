#!/usr/bin/env bun
// Checks the Nix package bundle and elpa-extra/, in a terminal. Run after `just tangle`.
//
// Starts Emacs from the bundle of the working tree in a copy of the config dir whose
// elpa-extra/ holds fake packages: one the bundle lacks and one that duplicates a bundle package.

import { mkdirSync, readdirSync, symlinkSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { dir, requireCompiledInit, tmp, useCurrentBundle } from "./lib/emacs";
import { report, runStart, type Probe } from "./lib/moments";

const extraPackages: Record<string, Record<string, string>> = {
  "toy-check-extra-0.1": {
    "toy-check-extra-pkg.el": `(define-package "toy-check-extra" "0.1" "Fake package for check-bundle.ts" nil)`,
    "toy-check-extra-autoloads.el": `(autoload 'toy-check-extra-hello "toy-check-extra")`,
    "toy-check-extra.el": `(defun toy-check-extra-hello () "extra")\n(provide 'toy-check-extra)`,
  },
  "dash-99": {
    "dash-pkg.el": `(define-package "dash" "99" "Fake duplicate of a bundle package" nil)`,
    "dash-autoloads.el": "(defvar toy-check-dash-shadowed t)",
    "dash.el": "(defvar toy-check-dash-shadowed t)\n(provide 'dash)",
  },
};

const checks: Probe[] = [
  { name: "init loads the bundle", at: "init", form: "(and toy/nix-bundle t)", is: "t" },
  { name: "init spawns no process", at: "init", form: "(reverse toy-moments-processes)", is: "nil" },
  { name: "init does not load package.el", at: "init", form: "(featurep 'package)", is: "nil" },
  { name: "init does not load finder-inf", at: "init", form: "(featurep 'finder-inf)", is: "nil" },
  { name: "a bundle package counts as installed", at: "init", form: "(and (package-installed-p 'magit) t)", is: "t" },
  {
    name: "installs nothing the bundle has",
    at: "settled",
    form: `(directory-files package-user-dir nil "\\\\\`[^.]")`,
    is: `("dash-99" "toy-check-extra-0.1")`,
  },
  { name: "activates an elpa-extra package", at: "init", form: "(and (memq 'toy-check-extra package-activated-list) t)", is: "t" },
  { name: "an elpa-extra package loads", at: "settled", form: "(toy-check-extra-hello)", is: `"extra"` },
  {
    name: "the bundle wins over elpa-extra",
    at: "settled",
    form: `(string-prefix-p (expand-file-name package-user-dir) (locate-library "dash"))`,
    is: "nil",
  },
  { name: "skips a duplicate's autoloads", at: "init", form: "(boundp 'toy-check-dash-shadowed)", is: "nil" },
  {
    name: "puts elpa-extra behind the bundle",
    at: "settled",
    form: `(< (seq-position load-path (locate-library "s") (lambda (dir file) (string-prefix-p dir file)))
             (seq-position load-path (expand-file-name "toy-check-extra-0.1" package-user-dir)))`,
    is: "t",
  },
];

requireCompiledInit();
await useCurrentBundle();
const overlay = join(tmp, "overlay");
mkdirSync(overlay);
for (const name of readdirSync(dir)) if (name !== "elpa-extra") symlinkSync(join(dir, name), join(overlay, name));
for (const [pkg, files] of Object.entries(extraPackages)) {
  mkdirSync(join(overlay, "elpa-extra", pkg), { recursive: true });
  for (const [name, text] of Object.entries(files)) writeFileSync(join(overlay, "elpa-extra", pkg, name), text);
}
const cwd = join(tmp, "cwd");
mkdirSync(cwd);

const start = { run: ["emacs", "-nw", "--init-directory", overlay], cwd, instrument: ["processes" as const] };
report(await runStart("bundle", start, checks.map((check) => ({ check, label: check.name }))));
