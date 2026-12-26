#!/usr/bin/env bun
// A tmux sidebar at the right edge of every window, listing the projects open in tmux: all the worktrees of the
// window's own repository, those with a window of the others, then the windows outside any repository.
//
// A daemon runs as long as tmux does, also while the sidebar is hidden, and keeps the rows of the picker ready too. It
// polls tmux and draws into the terminals of all the panes, which only run a small shell loop that sends their keys back
// through a fifo. It also repairs what tmux commands do to them (missing, misplaced, rescaled, left alone in a window).
//
// perf: bindings and hooks only set options and wake the daemon with `wait-for`, as run-shell would start fish.
//
// Agent marks come from the pane option @agent, and their order from @agent_at, both set by tool/claude/hooks/tmux-agent.sh.

import { $ } from "bun";
import {
  closeSync,
  constants,
  existsSync,
  mkdirSync,
  openSync,
  readdirSync,
  readFileSync,
  renameSync,
  rmSync,
  writeFileSync,
  writeSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { basename, dirname, join, resolve } from "node:path";
import { grey, lavender, lightGreen, mint, red } from "../../tool/tmux/palette";
import type { Worktree } from "./wt";

const USAGE = `usage:
  wt-sidebar [toggle|on|off]
  wt-sidebar start|stop              the daemon
  wt-sidebar clean-save FILE         (tmux-resurrect hook) drop the sidebars from a saved session`;

const DEFAULT_WIDTH = 30;
const MIN_WIDTH = 12;
const MIN_WINDOW_WIDTH = 90;
const TITLE = "wt-sidebar";
const TICK_MS = 1000;
const AUTOSAVE_CHECK_MS = 60_000;
const CHANNEL = "wt-sidebar";

const HOOKS = [
  "after-new-window",
  "after-new-session",
  "after-split-window",
  "after-kill-pane",
  "pane-exited",
  "window-resized",
  "window-layout-changed",
  "window-pane-changed",
  "session-window-changed",
  "client-session-changed",
].map((name) => `${name}[90]`);

// $0 is the fifo. An arrow key arrives as ESC and two more characters
const READ_KEYS = `
trap '' INT QUIT TSTP
stty -echo -icanon
while IFS= read -rsn1 key; do
  if [ "$key" = $'\\e' ]; then
    IFS= read -rsn2 -t1 rest
    case $rest in '[A' | OA) key=k ;; '[B' | OB) key=j ;; '[C' | OC) key=l ;; '[D' | OD) key=h ;; *) key=q ;; esac
  fi
  printf '%s %s\\n' "$TMUX_PANE" "\${key:-enter}" >"$0"
done`;

const sleep = Bun.sleep;

// `-u`: without a UTF-8 locale tmux would print non-ASCII paths as underscores
export async function tmux(...args: string[]): Promise<string> {
  const r = await $`tmux -u ${args}`.quiet().nothrow();
  if (r.exitCode !== 0) throw new Error(`tmux ${args[0]}: ${r.stderr.toString().trim()}`);
  return r.stdout.toString().replace(/\n$/, "");
}

const option = (name: string) => tmux("show", "-gqv", name);

// --------------------------------------------------------------------------------
// Layouts (the JSON form of tmux 3.8)
// --------------------------------------------------------------------------------

export type Cell = {
  t: "p" | "h" | "v";
  x: number;
  y: number;
  w: number;
  h: number;
  c?: Cell[];
  /** Pane id */
  I?: string;
  /** Only on floating panes, which sit outside the tiling */
  z?: number;
};
export type Layout = { V: number; L: Cell };

const tiled = (cell: Cell) => (cell.c ?? []).filter((c) => c.z === undefined);

/** Splits total cells, less the borders between them, in proportion to sizes. */
export function proportion(sizes: number[], total: number): number[] {
  const available = total - (sizes.length - 1);
  const sum = sizes.reduce((a, b) => a + b, 0);
  const out = sizes.map((size) => Math.max(1, Math.floor((size * available) / sum)));
  let rest = available - out.reduce((a, b) => a + b, 0);
  for (let i = 0; rest > 0; i = (i + 1) % out.length, rest--) out[i]++;
  return out;
}

function place(cell: Cell, x: number, y: number, w: number, h: number) {
  Object.assign(cell, { x, y, w, h });
  if (cell.t === "p") return;
  const horizontal = cell.t === "h";
  const children = tiled(cell);
  const sizes = proportion(
    children.map((c) => (horizontal ? c.w : c.h)),
    horizontal ? w : h,
  );
  let offset = horizontal ? x : y;
  children.forEach((child, i) => {
    if (horizontal) place(child, offset, y, sizes[i], h);
    else place(child, x, offset, w, sizes[i]);
    offset += sizes[i] + 1;
  });
}

/** Gives the sidebar, the last column, its width back and scales the rest. Null when it is not the last column. */
export function fit({ V, L }: Layout, sidebar: string, width: number): Layout | null {
  const root = structuredClone(L);
  const columns = tiled(root);
  const last = columns.at(-1);
  if (root.t !== "h" || last?.I !== sidebar || columns.length < 2) return null;
  const content: Cell = { ...root, c: columns.slice(0, -1) };
  place(content, root.x, root.y, root.w - width - 1, root.h);
  place(last, root.x + root.w - width, root.y, width, root.h);
  return { V, L: root };
}

/** The layout once the sidebar is gone. Null when it is not a column of its own. */
export function without({ V, L }: Layout, sidebar: string): Layout | null {
  const root = structuredClone(L);
  if (root.t !== "h" || !tiled(root).some((c) => c.I === sidebar)) return null;
  root.c = root.c!.filter((c) => c.I !== sidebar);
  // tmux has no split with a single child
  const next = root.c.length === 1 ? root.c[0] : root;
  place(next, root.x, root.y, root.w, root.h);
  return { V, L: next };
}

// --------------------------------------------------------------------------------
// Rows
// --------------------------------------------------------------------------------

export type Row = {
  label: string;
  path: string;
  window?: string;
  agents: string[];
  /** When its agents last reported, in seconds */
  at?: number;
  /** The name of the window, where a worktree has several */
  hint?: string;
};
/** A repository, its main checkout first. */
export type Project = { name: string; rows: Row[] };
/** What a click on a line does: go to the window, or open one at the path. */
type Target = { path: string; window?: string; section?: number } | null;

/** Tells rows apart: a worktree has one for each of its windows, and a window outside any repository has no path. */
export const keyOf = ({ path, window }: { path: string; window?: string }) => `${path}\t${window ?? ""}`;

export function label(main: string, path: string): string {
  const ws = `${main}-ws/`;
  return path.startsWith(ws) ? path.slice(ws.length) : basename(path);
}

/** The innermost worktree holding the path. */
export function owner(trees: Worktree[], path: string): Worktree | undefined {
  return trees
    .filter((t) => path === t.path || path.startsWith(`${t.path}/`))
    .sort((a, b) => b.path.length - a.path.length)[0];
}

const rgb = (hex: string) => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16)).join(";");
export const fg = (hex: string) => `\x1b[38;2;${rgb(hex)}m`;
const bg = (hex: string) => `\x1b[48;2;${rgb(hex)}m`;
export const RESET = "\x1b[0m";
export const BOLD = "\x1b[1m";

const MARKS: [state: string, mark: string, color: string][] = [
  ["busy", "●", lavender],
  ["done", "✓", mint],
  ["wait", "!", red],
];

export function truncate(s: string, width: number): string {
  if (Bun.stringWidth(s) <= width) return s;
  let out = "";
  for (const ch of s) {
    if (Bun.stringWidth(out + ch) > width - 1) break;
    out += ch;
  }
  return `${out}…`;
}

function drawRow(row: Row, indent: string, current: boolean, selected: boolean, width: number): string {
  const marks = MARKS.flatMap(([state, mark, color]) =>
    row.agents.filter((a) => a === state).map(() => ({ mark, color })),
  );
  const room = width - 3 - indent.length - marks.length;
  const name = indent + truncate(row.label, room);
  const left = room + indent.length - Bun.stringWidth(name);
  const hint = row.hint && left > 3 ? ` ${truncate(row.hint, left - 1)}` : "";
  const gap = " ".repeat(left - Bun.stringWidth(hint) + 1);
  // The colors of the window tabs, but for the current row: a light background under the usual text
  const base = current
    ? bg(lightGreen)
    : row.agents.includes("wait")
      ? fg(red) + BOLD
      : row.agents.includes("done")
        ? fg(mint) + BOLD
        : row.window
          ? indent
            ? ""
            : BOLD
          : fg(grey);
  const drawn = marks.map(({ mark, color }) => fg(color) + mark).join("");
  return `${base}${selected ? "▌" : " "}${name}${hint && fg(grey) + hint}${gap}${drawn} ${RESET}`;
}

type Size = { width: number; height: number };
type Line = { section: number; indent: string; row?: Row; text?: string };

function layOut(projects: Project[], others: Row[], height: number, current?: string): Line[] {
  const blocks = projects.map(({ rows }, section) => {
    const main = rows[0].path;
    const expanded = rows.some((r) => keyOf(r) === current);
    return rows
      .filter((r) => expanded || r.path === main || r.window)
      .map((row): Line => ({ section, indent: row.path === main ? "" : " ", row }));
  });
  if (others.length > 0) {
    const section = projects.length;
    blocks.push([
      { section, indent: "", text: "other" },
      ...others.map((row): Line => ({ section, indent: " ", row })),
    ]);
  }
  // Single lines stack up, larger blocks stand apart
  const lines = blocks.flatMap((block, i) =>
    i > 0 && (block.length > 1 || blocks[i - 1].length > 1) ? [{ section: -1, indent: "" }, ...block] : block,
  );
  // Idle worktrees make room, so that everything open stays in sight
  const excess = lines.length - height;
  const idle = lines.filter((l) => l.row && l.indent && !l.row.window && keyOf(l.row) !== current);
  if (excess > 0 && idle.length > 0) {
    const dropped = new Set(idle.slice(-(excess + 1)));
    const first = lines.findIndex((l) => dropped.has(l));
    lines[first] = { section: -1, indent: " ", text: `+${dropped.size} more` };
    return lines.filter((l) => !dropped.has(l)).slice(0, height);
  }
  return lines.slice(0, height);
}

/** The current and selected rows are given by their keys. */
export function draw(
  projects: Project[],
  others: Row[],
  { width, height }: Size,
  current?: string,
  selected?: string,
) {
  const laid = layOut(projects, others, height, current);
  const lines = laid.map(({ row, indent, text }) => {
    if (!row) return text ? `${fg(grey)} ${indent}${text}${RESET}` : "";
    return drawRow(row, indent, keyOf(row) === current, keyOf(row) === selected, width);
  });
  const targets = laid.map(({ row, section }): Target => row ? { path: row.path, window: row.window, section } : null);
  // On the alternate screen tmux cuts the lines of a shrinking pane instead of wrapping them.
  // Hide the cursor and stop wrapping, then draw over the old frame line by line: clearing first would flicker
  const text = `\x1b[?1049h\x1b[?25l\x1b[?7l\x1b[H${lines.map((l) => `${l}\x1b[K`).join("\r\n")}\x1b[J`;
  return { text, targets };
}

// --------------------------------------------------------------------------------
// Daemon
// --------------------------------------------------------------------------------

export type Pane = {
  id: string;
  window: string;
  path: string;
  agent: string;
  /** When the agent last reported, in seconds. Outlives the mark, which goes away once seen */
  agentAt: number;
  tty: string;
  active: boolean;
  /** Active before the current one */
  last: boolean;
  sidebar: boolean;
  left: number;
  width: number;
  height: number;
};
export type Window = { id: string; name: string; width: number; zoomed: boolean; visible: boolean; panes: Pane[] };

const FIELDS = [
  "pane_id",
  "window_id",
  "window_width",
  "window_zoomed_flag",
  "window_active",
  "session_attached",
  "pane_tty",
  "pane_active",
  "pane_last",
  "pane_left",
  "pane_width",
  "pane_height",
  "@wt_sidebar",
  "@wt_sidebar_pid",
  "@wt_sidebar_on",
  "@wt_sidebar_click",
  "@agent",
  "@agent_at",
  "window_name",
  "pane_current_path",
];

/** Global options, read along with the panes */
const state = { pid: "", on: false, click: "" };

export async function listWindows(): Promise<Map<string, Window>> {
  const out = await tmux("list-panes", "-a", "-F", FIELDS.map((f) => `#{${f}}`).join("\t"));
  const windows = new Map<string, Window>();
  for (const line of out.split("\n")) {
    const [id, wid, width, zoomed, shown, attached, tty, active, last, left, w, h, sidebar, pid, on, clicked, agent, agentAt, name, path] =
      line.split("\t");
    Object.assign(state, { pid, on: on === "1", click: clicked });
    const window = windows.get(wid) ?? { id: wid, name, width: +width, zoomed: zoomed === "1", visible: false, panes: [] };
    windows.set(wid, window);
    if (shown === "1" && attached !== "0") window.visible = true;
    // Windows linked to several sessions are listed once for each
    if (window.panes.some((p) => p.id === id)) continue;
    window.panes.push({
      id,
      window: wid,
      path,
      agent,
      agentAt: +agentAt,
      tty,
      active: active === "1",
      last: last === "1",
      sidebar: sidebar === "1",
      left: +left,
      width: +w,
      height: +h,
    });
  }
  return windows;
}

const layoutOf = async (window: string): Promise<Layout> =>
  JSON.parse(await tmux("display", "-p", "-t", window, "#{window_layout}"));

const fifo = () => join(tmpdir(), `wt-sidebar-${process.pid}.fifo`);

/** The width shared by all the sidebars */
let shared = DEFAULT_WIDTH;
const widthIn = (window: Window) => Math.min(shared, Math.floor(window.width / 2));

/** The layout of each window without the sidebar, and with it: while that one stands, hiding brings the other back */
const layouts = new Map<string, { before: string; shown: string }>();
/** A layout also tells the active pane, which may have changed since. */
const unfocused = (layout: string) => layout.replaceAll(',"a":true', "");

async function addPane(window: Window, scene: ReturnType<typeof survey>) {
  const width = widthIn(window);
  const layout = ["display", "-p", "-t", window.id, "#{window_layout}"];
  const out = await tmux(
    ...[...layout, ";"],
    ...["split-window", "-dhf", "-l", `${width}`, "-P", "-F", "#{pane_id} #{pane_tty} #{pane_height}"],
    ...["-t", window.id, "-c", "/", "bash", "-c", READ_KEYS, fifo(), ";"],
    ...layout,
  );
  const [before, made, shown] = out.split("\n");
  layouts.set(window.id, { before: unfocused(before), shown: unfocused(shown) });
  const [id, tty, height] = made.split(" ");
  // perf: before anything else, so that it does not show up empty
  paint(tty, draw(scene.projects, scene.others, { width, height: +height }, scene.currentOf(window)).text);
  await tmux("set", "-p", "-t", id, "@wt_sidebar", "1", ";", "select-pane", "-t", id, "-T", TITLE);
}

async function removePane(pane: Pane) {
  const now = await tmux("display", "-p", "-t", pane.window, "#{window_layout}");
  const known = layouts.get(pane.window);
  layouts.delete(pane.window);
  const next = known?.shown === unfocused(now) ? known.before : JSON.stringify(without(JSON.parse(now), pane.id));
  // In one go, so that programs are resized once
  const restore = next === "null" ? [] : [";", "select-layout", "-t", pane.window, next];
  await tmux("kill-pane", "-t", pane.id, ...restore);
}

/** Each window's width and panes at the last look, to tell a sidebar resized by hand from one tmux rescaled */
const shapes = new Map<string, string>();
/** Whether this tick took over a new width: the other windows then follow it instead of setting theirs */
let resized = false;

/** Repairs one window. Returns whether its panes changed. */
async function repair(window: Window, scene: () => ReturnType<typeof survey>): Promise<boolean> {
  const bars = window.panes.filter((p) => p.sidebar);
  const content = window.panes.filter((p) => !p.sidebar);
  if (content.length === 0) {
    await tmux("kill-window", "-t", window.id);
    return true;
  }
  // Changing the layout would unzoom it
  if (window.zoomed) return false;

  const [bar, ...extra] = bars;
  if (!bar) {
    if (!state.on || window.width < MIN_WINDOW_WIDTH) return false;
    await addPane(window, scene());
    return true;
  }
  if (!state.on || extra.length > 0 || window.width < MIN_WINDOW_WIDTH) {
    await removePane(extra[0] ?? bar);
    return true;
  }
  const shape = [window.width, ...window.panes.map((p) => p.id)].join(" ");
  const same = shapes.get(window.id) === shape;
  shapes.set(window.id, shape);
  const atEdge = bar.left + bar.width === window.width;
  if (atEdge && bar.width === widthIn(window)) return false;
  if (atEdge && same && !resized) {
    resized = true;
    shared = Math.max(MIN_WIDTH, bar.width);
    await tmux("set", "-g", "@wt_sidebar_width", `${shared}`);
    // Its own window may still need the limits
    if (bar.width === widthIn(window)) return true;
  }
  const next = fit(await layoutOf(window.id), bar.id, widthIn(window));
  // Swapped or rotated away from the edge
  if (next) await tmux("select-layout", "-t", window.id, JSON.stringify(next));
  else await removePane(bar);
  return true;
}

const read = (...path: string[]) => {
  try {
    return readFileSync(join(...path), "utf8").trim();
  } catch {
    return undefined;
  }
};

/** The main checkout of the repository holding the path, and its git directory. */
function findRepo(path: string): { main: string; git: string } | undefined {
  for (let dir = path; ; dir = dirname(dir)) {
    const dotGit = join(dir, ".git");
    if (existsSync(join(dotGit, "HEAD"))) return { main: dir, git: dotGit };
    const link = read(dotGit)?.match(/^gitdir: (.+)/)?.[1];
    if (link) {
      const own = resolve(dir, link);
      const common = read(own, "commondir");
      // A submodule has a git directory elsewhere but is not a linked worktree
      if (!common) return { main: dir, git: own };
      const git = resolve(own, common);
      return { main: dirname(git), git };
    }
    if (dir === dirname(dir)) return undefined;
  }
}

/** Like `git worktree list`, less the ones whose folder is gone. perf: reads git's files, as starting git for each repository took most of the time. */
export function readWorktrees(path: string): Worktree[] {
  const repo = findRepo(path);
  if (!repo) return [];
  const { main, git } = repo;
  const branch = (dir: string) => read(dir, "HEAD")?.match(/^ref: refs\/heads\/(.+)/)?.[1] ?? "";
  const names = existsSync(join(git, "worktrees")) ? readdirSync(join(git, "worktrees")) : [];
  const linked = names.flatMap((name) => {
    const dir = join(git, "worktrees", name);
    const dotGit = read(dir, "gitdir");
    if (!dotGit || !existsSync(resolve(dir, dotGit))) return [];
    return [{ path: dirname(resolve(dir, dotGit)), branch: branch(dir), locked: existsSync(join(dir, "locked")) }];
  });
  linked.sort((a, b) => (a.path < b.path ? -1 : 1));
  return [{ path: main, branch: branch(git), locked: false }, ...linked];
}

/** The worktrees of the repository holding each path. Paths of one repository share the array. */
export function reposOf(paths: Iterable<string>): Map<string, Worktree[]> {
  const byMain = new Map<string, Worktree[]>();
  const byPath = new Map<string, Worktree[]>();
  for (const path of paths) {
    if (byPath.has(path)) continue;
    const main = findRepo(path)?.main;
    const trees = (main && byMain.get(main)) || readWorktrees(path);
    if (main) byMain.set(main, trees);
    byPath.set(path, trees);
  }
  return byPath;
}

const frames = new Map<string, string>();
/** When each window was last on screen, to pick among several of one worktree */
export const seen = new Map<string, number>();

export const agentsOf = (panes: Pane[]) => ({
  agents: panes.map((p) => p.agent).filter(Boolean),
  at: Math.max(0, ...panes.map((p) => p.agentAt)),
});

export function rowsOf(trees: Worktree[], panes: Pane[]): Row[] {
  const main = trees[0].path;
  const owned = Map.groupBy(panes, (p) => owner(trees, p.path));
  const sizes = Map.groupBy(panes, (p) => p.window);
  const rows = trees.map((tree) => {
    const here = owned.get(tree) ?? [];
    // Windows at least half of whose panes are in the worktree come first: a stray pane does not make a window its own
    const window: string | undefined = [...Map.groupBy(here, (p) => p.window)]
      .map(([id, own]) => ({ id, home: own.length * 2 >= sizes.get(id)!.length }))
      .sort((a, b) => +b.home - +a.home || (seen.get(b.id) ?? 0) - (seen.get(a.id) ?? 0))[0]?.id;
    return { label: label(main, tree.path), path: tree.path, window, ...agentsOf(here) };
  });
  return [rows[0], ...rows.slice(1).filter((r) => r.window), ...rows.slice(1).filter((r) => !r.window)];
}

/** Like rowsOf, but with a row for each window of a worktree, in the order of the windows. */
function windowRowsOf(trees: Worktree[], windows: Window[]): Row[] {
  // perf: find the worktree of each pane once
  const owned = new Map<Worktree | undefined, Map<Window, Pane[]>>();
  for (const window of windows)
    for (const [tree, panes] of Map.groupBy(
      window.panes.filter((p) => !p.sidebar),
      (p) => owner(trees, p.path),
    ))
      owned.set(tree, (owned.get(tree) ?? new Map()).set(window, panes));
  const rows = trees.map((tree): Row[] => {
    const base = { label: label(trees[0].path, tree.path), path: tree.path };
    const open = [...(owned.get(tree) ?? [])].map(([window, panes]) => ({
      ...base,
      window: window.id,
      hint: window.name,
      ...agentsOf(panes),
    }));
    if (open.length === 0) return [{ ...base, agents: [] }];
    return open.length === 1 ? [{ ...open[0], hint: undefined }] : open;
  });
  const linked = rows.slice(1);
  return [...rows[0], ...linked.filter((r) => r[0].window).flat(), ...linked.filter((r) => !r[0].window).flat()];
}

/** Orders rows as the picker does, by the state of their agents, then by the latest report. */
export function rearrange(projects: Project[], others: Row[]) {
  const rank = (row: Row) => {
    const state = ["wait", "done", "busy"].findIndex((s) => row.agents.includes(s));
    return state >= 0 ? state : row.window ? 3 : 4;
  };
  const compare = (a: Row, b: Row) => rank(a) - rank(b) || (b.at ?? 0) - (a.at ?? 0);
  const sorted = projects.map(({ name, rows }) => {
    const [main, linked] = [true, false].map((is) => rows.filter((r) => (r.path === rows[0].path) === is).sort(compare));
    return { name, rows: [...main, ...linked] };
  });
  const top = new Map(sorted.map((p) => [p, p.rows.toSorted(compare)[0]]));
  return { projects: sorted.sort((a, b) => compare(top.get(a)!, top.get(b)!)), others: others.toSorted(compare) };
}

/** The key of the selected row of each focused sidebar */
const selected = new Map<string, string>();
const targetsOf = new Map<string, Target[]>();
/** The window whose sidebar takes the focus, once it has one */
let focusNext: string | undefined;

/** What there is to list, whichever window shows it. */
function survey(windows: Map<string, Window>) {
  const content = [...windows.values()].flatMap((w) => w.panes.filter((p) => !p.sidebar));
  const treesAt = reposOf(content.map((p) => p.path));
  const projects = [...new Set(treesAt.values())]
    .filter((trees) => trees.length > 0)
    .map((trees) => ({ name: basename(trees[0].path), rows: windowRowsOf(trees, [...windows.values()]) }))
    .sort((a, b) => a.name.localeCompare(b.name) || a.rows[0].path.localeCompare(b.rows[0].path));
  const inRepo = (p: Pane) => treesAt.get(p.path)!.length > 0;
  const others = [...windows.values()]
    .filter((w) => !w.panes.some((p) => !p.sidebar && inRepo(p)))
    .map((w) => ({ label: w.name, path: "", window: w.id, ...agentsOf(w.panes) }));
  /** The key of the row a window is on */
  const currentOf = (window: Window) => {
    const own = window.panes.filter((p) => !p.sidebar);
    const focused = own.find((p) => p.active) ?? own.find((p) => p.last) ?? own[0];
    const here = focused && (inRepo(focused) ? focused : own.find(inRepo));
    const path = here && owner(treesAt.get(here.path)!, here.path)?.path;
    return keyOf({ path: path ?? "", window: window.id });
  };
  return { ...rearrange(projects, others), currentOf };
}

function paint(terminal: string, text: string) {
  const tty = openSync(terminal, constants.O_WRONLY | constants.O_NOCTTY);
  writeSync(tty, text);
  closeSync(tty);
}

function redraw(windows: Map<string, Window>) {
  const { projects, others, currentOf } = survey(windows);
  const keys = new Set([...projects.flatMap((p) => p.rows), ...others].map(keyOf));
  for (const window of windows.values()) {
    const bar = window.panes.find((p) => p.sidebar);
    if (!bar) continue;
    const current = currentOf(window);
    if (!bar.active) selected.delete(bar.id);
    // A row goes away with its window, and changes as an idle worktree gets one
    else if (!keys.has(selected.get(bar.id) ?? "")) selected.set(bar.id, current);
    const { text, targets } = draw(projects, others, bar, current, selected.get(bar.id));
    targetsOf.set(bar.id, targets);
    const frame = `${bar.width}x${bar.height}${text}`;
    if (frames.get(bar.id) === frame) continue;
    paint(bar.tty, text);
    frames.set(bar.id, frame);
  }
}

async function press(pane: string, key: string) {
  const targets = (targetsOf.get(pane) ?? []).filter((t) => t !== null);
  const at = targets.findIndex((t) => keyOf(t) === selected.get(pane));
  const page = targetsOf.get(pane)?.length ?? 0;
  const move = (to: number) => {
    const target = targets[Math.min(Math.max(to, 0), targets.length - 1)];
    if (target) selected.set(pane, keyOf(target));
  };
  /** To the worktree last used in the previous or next project */
  const jump = (step: number) => {
    const sections = [...new Set(targets.map((t) => t.section))];
    const to = sections[sections.indexOf(targets[at]?.section) + step];
    const inside = targets.filter((t) => t.section === to);
    const last = inside.toSorted((a, b) => (seen.get(b.window ?? "") ?? 0) - (seen.get(a.window ?? "") ?? 0))[0];
    if (last) move(targets.indexOf(last));
  };
  // C-f, C-b, C-d and C-u arrive as control characters
  if (key === "j") move(at + 1);
  else if (key === "k") move(at - 1);
  else if (key === "h") jump(-1);
  else if (key === "l") jump(1);
  else if (key === "\x06") move(at + page);
  else if (key === "\x02") move(at - page);
  else if (key === "\x04") move(at + Math.ceil(page / 2));
  else if (key === "\x15") move(at - Math.ceil(page / 2));
  else if (key === "g") move(0);
  else if (key === "G") move(targets.length - 1);
  else if (key === "q") await leave(pane);
  else if (key === "enter" && targets[at]) {
    const from = await windowOf(pane);
    await leave(pane);
    // On the window's own row, enter it
    if (targets[at].window !== from) focusNext = await go(targets[at], pane);
  }
}

const rowsDir = () => join(tmpdir(), `wt-pick-${process.pid}`);
const prepared = new Map<string, string>();

/** Repairs the windows shown, or the others. Returns whether anything changed. */
async function settle(windows: Map<string, Window>, visible: boolean): Promise<boolean> {
  const some = [...windows.values()].filter((w) => w.visible === visible);
  let known: ReturnType<typeof survey> | undefined;
  const scene = () => (known ??= survey(windows));
  // Their panes may be gone by now
  const changed = await Promise.all(some.map((w) => repair(w, scene).catch((e) => (console.error(String(e)), false))));
  return changed.includes(true);
}

async function tick(windows: Map<string, Window>) {
  resized = false;
  // perf: what is on screen comes first
  for (const visible of [true, false]) {
    // One repair can call for another, as after removing a misplaced pane
    for (let round = 0; round < 3 && (await settle(windows, visible)); round++) windows = await listWindows();
    if (visible) redraw(windows);
  }
  if (focusNext) {
    const window = windows.get(focusNext);
    const bar = window?.panes.find((p) => p.sidebar);
    focusNext = undefined;
    // Focusing another pane would unzoom it
    if (bar && !window!.zoomed) {
      await tmux("select-pane", "-t", bar.id);
      windows = await listWindows();
    }
  }
  for (const window of windows.values()) if (window.visible) seen.set(window.id, Date.now());
  redraw(windows);
  await prepare([...windows.values()]);
}

/** Keeps the rows of the picker ready for the windows on screen. */
async function prepare(windows: Window[]) {
  const { picture, readCache, rowsFor } = await import("./pick");
  const cache = readCache();
  for (const { id } of windows.filter((w) => w.visible)) {
    const rows = rowsFor(windows, id, cache);
    if (prepared.get(id) === rows) continue;
    const file = join(rowsDir(), id);
    writeFileSync(`${file}.picture`, picture(rows));
    writeFileSync(`${file}~`, rows);
    renameSync(`${file}~`, file);
    prepared.set(id, rows);
  }
}

/**
 * tmux-continuum saves the layout from the status bar, so not while that is off or after reloading the configuration.
 * Its script does nothing until the interval has passed. The timestamp is set as the plugin loads. Without it the script
 * would save at once, over the layout about to be restored.
 */
async function autosave() {
  const [script, last] = await Promise.all([option("@continuum-save-script-path"), option("@continuum-save-last-timestamp")]);
  if (script && last) await $`${script}`.quiet().nothrow();
}

async function daemon() {
  let wake = () => {};
  let dirty = false;
  let stopping = false;
  const signal = () => {
    dirty = true;
    wake();
  };
  shared = +(await option("@wt_sidebar_width")) || DEFAULT_WIDTH;
  await $`mkfifo ${fifo()}`;
  mkdirSync(rowsDir(), { mode: 0o700 });
  // Opened for writing too, so that it does not end when the last writer closes it
  const reader = Bun.spawn(["bash", "-c", 'exec cat <>"$0"', fifo()], { stdout: "pipe", stderr: "ignore" });
  const keys: [pane: string, key: string][] = [];
  (async () => {
    const decoder = new TextDecoder();
    let rest = "";
    for await (const chunk of reader.stdout) {
      const lines = (rest + decoder.decode(chunk, { stream: true })).split("\n");
      rest = lines.pop()!;
      for (const line of lines) keys.push(line.split(" ") as [string, string]);
      signal();
    }
  })();
  process.on("exit", () => {
    reader.kill();
    waiter?.kill();
    rmSync(fifo(), { force: true });
    rmSync(rowsDir(), { recursive: true, force: true });
  });
  let waiter: Bun.Subprocess | undefined;
  (async () => {
    // A wake-up sent while nobody waits is kept for the next one
    do waiter = Bun.spawn(["tmux", "wait-for", CHANNEL], { stdio: ["ignore", "ignore", "ignore"] });
    while ((await waiter.exited) === 0 && (signal(), true));
  })();
  process.on("SIGTERM", () => {
    stopping = true;
    wake();
  });
  await tmux("set", "-g", "@wt_sidebar_version", version());
  await tmux("set", "-g", "@wt_sidebar_pid", `${process.pid}`, ";", "set", "-g", "@wt_pick_rows", rowsDir());

  let checked = Date.now();
  while (!stopping) {
    dirty = false;
    let windows = await listWindows().catch(() => undefined);
    // The server is gone, or another daemon took over
    if (!windows || state.pid !== `${process.pid}`) return;
    try {
      if (state.click) {
        const [pane, line, client] = state.click.split(" ");
        await tmux("set", "-gu", "@wt_sidebar_click");
        await click(pane, +line, client);
        windows = await listWindows();
      }
      for (const [pane, key] of keys.splice(0)) await press(pane, key);
      await tick(windows);
      if (Date.now() - checked >= AUTOSAVE_CHECK_MS) {
        checked = Date.now();
        // Not awaited, as the save itself may keep the script's output open
        autosave().catch((e) => console.error(String(e)));
      }
    } catch (e) {
      console.error(String(e));
    }
    if (dirty || stopping) continue;
    await Promise.race([sleep(TICK_MS), new Promise<void>((resolve) => (wake = resolve))]);
  }
}

// --------------------------------------------------------------------------------
// Commands
// --------------------------------------------------------------------------------

function alive(pid: string): boolean {
  try {
    return pid !== "" && process.kill(+pid, 0);
  } catch {
    return false;
  }
}

/** Of the code, so that reloading the tmux configuration replaces a daemon that runs an older one */
const version = () =>
  Bun.hash(["sidebar.ts", "pick.ts", "prs.ts", "wt.ts", "../../tool/tmux/palette.ts"].map((f) => readFileSync(join(import.meta.dir, f), "utf8")).join("")).toString(36);

async function start() {
  if (alive(await option("@wt_sidebar_pid"))) {
    if ((await option("@wt_sidebar_version")) === version()) return;
    const on = await option("@wt_sidebar_on");
    await stop();
    await tmux("set", "-g", "@wt_sidebar_on", on);
  }
  const poke = `wait-for -S ${CHANNEL}`;
  await tmux(
    ...HOOKS.flatMap((hook) => ["set-hook", "-g", hook, poke, ";"]),
    ...["set", "-g", "@resurrect-hook-post-save-layout", `${process.execPath} ${import.meta.path} clean-save`, ";"],
    ...["bind", "-n", "MouseDown1Pane", "if", "-F", "-t", "=", "#{@wt_sidebar}"],
    `set -gF @wt_sidebar_click "#{pane_id} #{mouse_y} #{client_name}" ; ${poke}`,
    "select-pane -t = ; send-keys -M",
  );
  const log = openSync(join(tmpdir(), "wt-sidebar.log"), "w");
  Bun.spawn([process.execPath, import.meta.path, "daemon"], { stdio: ["ignore", log, log], detached: true }).unref();
}

async function stop() {
  const pid = await option("@wt_sidebar_pid");
  if (alive(pid)) process.kill(+pid, "SIGTERM");
  for (let i = 0; i < 60 && alive(pid); i++) await sleep(50);
  const options = ["@wt_sidebar_pid", "@wt_sidebar_version", "@wt_sidebar_on", "@wt_pick_rows", "@resurrect-hook-post-save-layout"];
  await tmux(
    ...options.flatMap((name) => ["set", "-gu", name, ";"]),
    ...HOOKS.flatMap((hook) => ["set-hook", "-gu", hook, ";"]),
    // tmux's own default
    ...["bind", "-n", "MouseDown1Pane", "select-pane", "-t", "=", "\\;", "send-keys", "-M"],
  );
  const panes = [...(await listWindows()).values()].flatMap((w) => w.panes.filter((p) => p.sidebar));
  for (const pane of panes) await removePane(pane);
}

async function show(on: boolean) {
  await start();
  await tmux("set", "-g", "@wt_sidebar_on", on ? "1" : "", ";", "wait-for", "-S", CHANNEL);
}

const windowOf = (pane: string) => tmux("display", "-p", "-t", pane, "#{window_id}");

/** Focuses the pane used before the sidebar. */
async function leave(pane: string) {
  const window = await windowOf(pane);
  // There is none when the sidebar was focused by the death of a pane
  await tmux("select-pane", "-l", "-t", window).catch(() => tmux("select-pane", "-L", "-t", pane));
}

/** Returns the window it went to. */
export async function go(target: NonNullable<Target>, pane: string, client?: string): Promise<string> {
  const window = await windowOf(pane);
  if (!target.window) return tmux("new-window", "-a", "-P", "-F", "#{window_id}", "-t", window, "-c", target.path);
  const clients = (await tmux("list-clients", "-F", "#{client_name}\t#{window_id}")).split("\n");
  const name = client ?? clients.map((l) => l.split("\t")).find(([, shown]) => shown === window)?.[0];
  await tmux("switch-client", ...(name ? ["-c", name] : []), "-t", target.window);
  return target.window;
}

async function click(pane: string, line: number, client: string) {
  const target = targetsOf.get(pane)?.[line];
  if (target) await go(target, pane, client || undefined);
  else await tmux("select-pane", "-t", pane);
}

/** tmux-resurrect would restore the sidebars as shells. */
export function cleanSave(save: string): string {
  const field = { session: 1, window: 2, title: 6 };
  const lines = save.split("\n").map((l) => l.split("\t"));
  const isBar = (l: string[]) => l[0] === "pane" && l[field.title] === `${TITLE}`;
  const key = (l: string[]) => `${l[field.session]}\t${l[field.window]}`;
  const windows = new Set(lines.filter(isBar).map(key));
  return lines
    .filter((l) => !isBar(l))
    .map((l) => {
      if (l[0] !== "window" || !windows.has(key(l))) return l.join("\t");
      return l
        .map((value) => {
          if (!value.startsWith("{")) return value;
          const layout: Layout = JSON.parse(value);
          const bar = tiled(layout.L).at(-1)?.I;
          return JSON.stringify((bar && without(layout, bar)) || layout);
        })
        .join("\t");
    })
    .join("\n");
}

if (import.meta.main) {
  const [cmd = "toggle", ...args] = Bun.argv.slice(2);
  if (cmd === "on" || cmd === "off") await show(cmd === "on");
  else if (cmd === "toggle") await show((await option("@wt_sidebar_on")) !== "1");
  else if (cmd === "start") await start();
  else if (cmd === "stop") await stop();
  else if (cmd === "daemon") {
    await daemon();
    process.exit(0);
  } else if (cmd === "clean-save") writeFileSync(args[0], cleanSave(readFileSync(args[0], "utf8")));
  else {
    console.error(USAGE);
    process.exit(1);
  }
}
