#!/usr/bin/env bun
// The rows of the worktree picker (pick.sh): the worktrees of all the repositories, and the windows outside them.
//   pick.ts WINDOW                  print them for a picker opened from the window
//   pick.ts --prs WINDOW FILE       the same for pull requests, which take seconds
//   pick.ts --save                  only look all of that up, for wt.el in Emacs
//   pick.ts --refresh WINDOW FILE   look up what takes longer (changes, age, unopened repositories) for this and later
//                                   runs, and print the fzf action to update a picker showing the file if it differs
// The current window comes first, then the rows whose agent waits or has finished, the latest report
// first. Repositories not open in tmux come last.

import { $ } from "bun";
import { existsSync, mkdirSync, readFileSync, renameSync, statSync, writeFileSync } from "node:fs";
import { homedir } from "node:os";
import { basename, dirname, join } from "node:path";
import { green, grey, lavender, mint, red, yellow } from "../../tool/tmux/palette";
import {
  agentsOf,
  BOLD,
  fg,
  listWindows,
  owner,
  type Pane,
  readWorktrees,
  reposOf,
  RESET,
  type Row,
  rowsOf,
  seen,
  truncate,
  type Window,
} from "./sidebar";
import { fetchPrs, type Pr } from "./prs";
import type { Worktree } from "./wt";

/** Known a moment after the rest */
export type Details = { added?: number; removed?: number; age?: string; pr?: Pr };
export type Entry = Row & { project: string; branch: string; pane?: string; open: boolean; current: boolean } & Details;

const STATES: Record<string, { rank: number; text: string; color: string }> = {
  wait: { rank: 0, text: "! waiting", color: red },
  done: { rank: 1, text: "✓ done", color: mint },
  busy: { rank: 2, text: "● working", color: lavender },
};
const state = (e: Row) =>
  e.agents
    .map((a) => STATES[a])
    .filter(Boolean)
    .sort((a, b) => a.rank - b.rank)[0];
const rank = (e: Entry) => e.current ? -1 : (state(e)?.rank ?? (e.window ? 3 : e.open ? 4 : 5));

/** The pane to show for a window: its agent's, or else the active one. */
function mainPane(here: Pane[]): string | undefined {
  const agent = Object.keys(STATES).flatMap((s) => here.filter((p) => p.agent === s))[0];
  return (agent ?? here.find((p) => p.active) ?? here[0])?.id;
}

export function entries(repos: Worktree[][], windows: Window[], from?: string): Entry[] {
  const contents = windows.map((w) => ({ ...w, panes: w.panes.filter((p) => !p.sidebar) }));
  const panes = contents.flatMap((w) => w.panes);
  const all = repos.flat();
  const here = contents.find((w) => w.id === from)?.panes ?? [];
  const focused = here.find((p) => p.active) ?? here.find((p) => p.last) ?? here[0];
  const currentPath = [focused, ...here].map((p) => p && owner(all, p.path)?.path).find(Boolean);
  const inRepos = repos.flatMap((trees) => {
    const rows = rowsOf(trees, panes);
    const open = rows.some((r) => r.window);
    return rows.map((row) => {
      const current = row.path === currentPath;
      // The worktree may have other windows
      const window = current ? from : row.window;
      return {
        ...row,
        pane: mainPane(panes.filter((p) => p.window === window)),
        window,
        project: basename(trees[0].path),
        branch: trees.find((t) => t.path === row.path)!.branch,
        open,
        current,
      };
    });
  });
  const others = contents
    .filter((w) => !w.panes.some((p) => owner(all, p.path)))
    .map((w) => ({
      pane: mainPane(w.panes),
      label: w.name,
      path: w.panes[0]?.path ?? "",
      window: w.id,
      ...agentsOf(w.panes),
      project: "other",
      branch: "",
      open: true,
      current: w.id === from,
    }));
  return [...inRepos, ...others].sort((a, b) => rank(a) - rank(b) || (b.at ?? 0) - (a.at ?? 0));
}

/** Every repository known to ghq. It also lists the linked worktrees, whose .git is a file. */
async function ghqRepos(): Promise<string[]> {
  const list = (await $`ghq list -p`.quiet().nothrow()).stdout.toString().split("\n").filter(Boolean);
  return list.filter((dir) => statSync(join(dir, ".git"), { throwIfNoEntry: false })?.isDirectory());
}

async function details(repos: Worktree[][], all: Entry[]) {
  const ages = repos.map(async (trees) => {
    const refs = trees.filter((t) => t.branch).map((t) => `refs/heads/${t.branch}`);
    const format = "--format=%(refname:lstrip=2)%09%(committerdate:relative)";
    const r = await $`git -C ${trees[0].path} for-each-ref ${format} ${refs}`.quiet().nothrow();
    const byBranch = new Map(r.stdout.toString().split("\n").map((l) => l.split("\t") as [string, string]));
    const own = new Set(trees.map((t) => t.path));
    for (const e of all) if (own.has(e.path)) e.age = shortAge(byBranch.get(e.branch) ?? "");
  });
  // Reading the changes of every idle worktree would take too long
  const changes = all
    .filter((e) => e.window && e.branch)
    .map(async (e) => {
      const stat = (await $`git -C ${e.path} diff --shortstat HEAD`.quiet().nothrow()).stdout.toString();
      e.added = +(/(\d+) insertion/.exec(stat)?.[1] ?? 0);
      e.removed = +(/(\d+) deletion/.exec(stat)?.[1] ?? 0);
    });
  await Promise.all([...ages, ...changes]);
}

/** "3 days ago" becomes "3d". */
export function shortAge(relative: string): string {
  const [, n, unit] = /^(\d+) (second|minute|hour|day|week|month|year)/.exec(relative) ?? [];
  return n ? n + { second: "s", minute: "m", hour: "h", day: "d", week: "w", month: "mo", year: "y" }[unit]! : "";
}

/** The background of the selected row, as in pick.sh */
const SELECTED = "#dcefe6";

const pad = (s: string, width: number) => s + " ".repeat(Math.max(0, width - Bun.stringWidth(s)));

const CI_MARKS = { pass: fg(green) + "✓", fail: fg(red) + "✗", pending: fg(yellow) + "●" };

function drawPr(pr?: Pr): string {
  if (!pr) return "";
  const number = fg(grey) + `#${pr.number}` + RESET;
  if (pr.state === "MERGED") return `${number} ${fg(lavender)}merged${RESET}`;
  if (pr.state === "CLOSED") return `${number} ${fg(grey)}closed${RESET}`;
  return [number, pr.ci && CI_MARKS[pr.ci] + RESET, pr.draft && `${fg(grey)}draft${RESET}`].filter(Boolean).join(" ");
}

/** A header line, then one per entry. Path, window and pane come first, for the preview and the choice. */
export function format(all: Entry[]): string {
  const column = (cells: string[], max: number) => Math.min(max, Math.max(...cells.map((c) => Bun.stringWidth(c))));
  // Fixed, as longer names may still come with the unopened repositories
  const project = 24;
  const nameOf = (e: Entry) => e.branch || e.label;
  const branch = column(["BRANCH", ...all.map(nameOf)], 64);
  const line = (cells: string[]) => cells.join("  ");
  const header = line([
    ...[pad("STATUS", 9), pad("PROJECT", project), pad("BRANCH", branch)],
    ...[pad("PR", 14), pad("CHANGES", 11), "AGE"],
  ]);
  const rows = all.map((e) => {
    const s = state(e);
    const name = pad(truncate(nameOf(e), branch), branch);
    const changes = [e.added && fg(green) + `+${e.added}` + RESET, e.removed && fg(red) + `-${e.removed}` + RESET];
    const shown = line([
      s ? fg(s.color) + BOLD + pad(s.text, 9) + RESET : fg(green) + pad(e.current ? "  here" : "", 9) + RESET,
      fg(grey) + pad(truncate(e.project, project), project) + RESET,
      s ? fg(s.color) + BOLD + name + RESET : e.window ? BOLD + name + RESET : fg(grey) + name + RESET,
      pad(drawPr(e.pr), 14),
      pad(changes.filter(Boolean).join(" "), 11),
      fg(grey) + (e.age ?? "") + RESET,
    ]);
    return [e.path, e.window ?? "", e.pane ?? "", shown].join("\t");
  });
  return [`\t\t\t${header}`, ...rows].join("\n");
}

/** What fzf is about to draw (see pick.sh), for the moment it takes to start. */
export function picture(rows: string): string {
  const [header, ...lines] = rows.split("\n", 100).map((line) => line.split("\t")[3]);
  const color = (code: number, hex: string) =>
    `\x1b[${code};2;${[1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16)).join(";")}m`;
  const highlight = color(48, SELECTED);
  const shown = [`${fg(grey)}  ${header}`, ...lines.map((line, i) =>
    i === 0 ? `${highlight}${fg(green)}▌ ${RESET}${highlight}${line.replaceAll(RESET, RESET + highlight)}` : `  ${line}`,
  )];
  const count = rows.split("\n").length - 1;
  const info = `${count}/${count} +T`;
  // fzf leaves the last column empty
  const counter = `\x1b[1;999H\x1b[${info.length}D\x1b[38;5;101m${info}${RESET}`;
  // fzf shows the cursor before it moves it, so leave it where the prompt ends
  const prompt = "\x1b[1;3H\x1b[?25h";
  // From the bottom up: the lines below the edge land on the last one, where the right one then replaces them
  const placed = shown.map((line, i) => `\x1b[${i + 2};1H${line}\x1b[K${RESET}`).reverse();
  return `\x1b[?2026h\x1b[?1049h\x1b[?25l\x1b[?7l${placed.join("")}${counter}\x1b[?7h${prompt}\x1b[?2026l`;
}

/** What --refresh and --prs found the last time, the latter by the path of the worktree. */
type Cache = { repos: string[]; details: Record<string, Details>; prs: Record<string, Pr> };

const cacheFile = (name: string) => join(process.env.XDG_CACHE_HOME ?? join(homedir(), ".cache"), name);
const DETAILS = cacheFile("wt-pick.json");
const PRS = cacheFile("wt-prs.json");
const PRS_TTL_MS = 30_000;

function load<T>(file: string, otherwise: T): T {
  try {
    return JSON.parse(readFileSync(file, "utf8"));
  } catch {
    return otherwise;
  }
}

/** In one go, as the daemon may be reading. */
function save(file: string, value: unknown) {
  mkdirSync(dirname(file), { recursive: true });
  const part = `${file}.${process.pid}`;
  writeFileSync(part, JSON.stringify(value));
  renameSync(part, file);
}

export const readCache = (): Cache => ({
  ...load<Omit<Cache, "prs">>(DETAILS, { repos: [], details: {} }),
  prs: load(PRS, {}),
});

/** The worktree may have changed branches since. */
const withPr = (e: Entry, prs: Cache["prs"]): Entry =>
  prs[e.path]?.branch === e.branch ? { ...e, pr: prs[e.path] } : e;

function collect(windows: Window[], unopened: string[], from: string) {
  const opened = reposOf(windows.flatMap((w) => w.panes.filter((p) => !p.sidebar).map((p) => p.path))).values();
  const all = [...opened, ...unopened.map(readWorktrees)].filter((trees) => trees.length > 0);
  const repos = [...new Map(all.map((trees) => [trees[0].path, trees])).values()];
  return { repos, all: entries(repos, windows, from) };
}

export function rowsFor(windows: Window[], from: string, cache: Cache): string {
  const { all } = collect(windows, cache.repos, from);
  return format(all.map((e) => withPr({ ...e, ...cache.details[e.path] }, cache.prs)));
}

/** Among several windows of a worktree, keep to the ones shown. */
function keepWindows(shown: string) {
  for (const line of shown.split("\n")) seen.set(line.split("\t")[1], 1);
}

/** What fzf does to show the new rows in place of any of the shown ones. */
export function reloading(file: string, shown: string[], rows: string): string {
  const reload = `reload-sync(cat '${file}')`;
  const keys = (text: string) => text.split("\n").map((line) => line.split("\t", 2).join("\t")).join("\n");
  // Tracking finds the selected row again if it moved, but hides the cursor and dims the prompt meanwhile
  return shown.every((s) => keys(s) === keys(rows)) ? `toggle-track+${reload}+toggle-track` : reload;
}

/** Whether fzf shows the rows given to it at first or the ones of an earlier call is not known. */
function replaceRows(file: string, shown: string, rows: string) {
  const next = `${file}.new`;
  const earlier = existsSync(next) ? [readFileSync(next, "utf8")] : [];
  writeFileSync(next, rows);
  console.log(reloading(next, [shown, ...earlier], rows));
}

async function saveDetails(from: string): Promise<Entry[]> {
  const [windows, unopened] = await Promise.all([listWindows(), ghqRepos()]);
  const { repos, all } = collect([...windows.values()], unopened, from);
  await details(repos, all);
  const found = all.map(({ path, added, removed, age }) => [path, { added, removed, age }]);
  save(DETAILS, { repos: unopened, details: Object.fromEntries(found) });
  return all;
}

async function refresh(from: string, file: string) {
  const shown = readFileSync(file, "utf8");
  keepWindows(shown);
  const all = await saveDetails(from);
  const { prs } = readCache();
  const rows = format(all.map((e) => withPr(e, prs)));
  if (rows !== shown) replaceRows(file, shown, rows);
}

async function savePrs() {
  const { repos } = collect([...(await listWindows()).values()], await ghqRepos(), "");
  const asked = repos.map((trees) => ({
    path: trees[0].path,
    // The main checkout is mostly on a branch without a pull request
    trees: trees.filter((t, i) => t.branch && (i > 0 || !["main", "master"].includes(t.branch))),
  }));
  const found = await fetchPrs(asked.map(({ path, trees }) => ({ path, branches: trees.map((t) => t.branch) })));
  const prs = asked.flatMap(({ trees }, i) => trees.map((t) => [t.path, found[i].get(t.branch)] as const));
  save(PRS, Object.fromEntries(prs.filter(([, pr]) => pr)));
}

async function refreshPrs(from: string, file: string) {
  const age = Date.now() - (statSync(PRS, { throwIfNoEntry: false })?.mtimeMs ?? 0);
  if (age < PRS_TTL_MS) return;
  const shown = readFileSync(file, "utf8");
  keepWindows(shown);
  const before = JSON.stringify(readCache().prs);
  // On its own, so that it finishes even if the picker is closed first
  const fetching = Bun.spawn([process.execPath, import.meta.path, "--save-prs"], {
    stdio: ["ignore", "ignore", "ignore"],
    detached: true,
  });
  await fetching.exited;
  const cache = readCache();
  if (JSON.stringify(cache.prs) !== before)
    replaceRows(file, shown, rowsFor([...(await listWindows()).values()], from, cache));
}

if (import.meta.main) {
  const [first, ...rest] = Bun.argv.slice(2);
  if (first === "--refresh") await refresh(rest[0], rest[1]);
  else if (first === "--prs") await refreshPrs(rest[0], rest[1]);
  else if (first === "--save-prs") await savePrs();
  else if (first === "--save") await Promise.all([saveDetails(""), savePrs()]);
  else process.stdout.write(rowsFor([...(await listWindows()).values()], first, readCache()));
}
