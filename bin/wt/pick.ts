#!/usr/bin/env bun
// Picks a worktree among all the repositories, or a window outside them, and goes to its window or opens one.
//   wt-pick                 in a pane
//   wt-pick PANE CLIENT     in a popup: the client shows the window of each row behind it, and returns on cancel
//   wt-pick --list [WINDOW] print the rows with the columns that take longer: changes and age
// The current window comes first, then the rows whose agent waits or has finished. Repositories not open in tmux come
// last.

import { $ } from "bun";
import { statSync } from "node:fs";
import { basename, join } from "node:path";
import { green, grey, lavender, mint, red } from "../../tool/tmux/palette";
import { BOLD, fg, go, listWindows, owner, type Pane, Repos, RESET, type Row, rowsOf, tmux, truncate, type Window, windowOf } from "./sidebar";
import { type Worktree, worktrees } from "./wt";

/** Known a moment after the rest */
export type Details = { added?: number; removed?: number; age?: string };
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
      agents: w.panes.map((p) => p.agent).filter(Boolean),
      project: "other",
      branch: "",
      open: true,
      current: w.id === from,
    }));
  return [...inRepos, ...others].sort((a, b) => rank(a) - rank(b));
}

/** Every repository known to ghq. It also lists the linked worktrees, whose .git is a file. */
async function ghqRepos(): Promise<Worktree[][]> {
  const list = (await $`ghq list -p`.quiet().nothrow()).stdout.toString().split("\n").filter(Boolean);
  const mains = list.filter((dir) => statSync(join(dir, ".git"), { throwIfNoEntry: false })?.isDirectory());
  return Promise.all(mains.map((dir) => worktrees(dir).catch(() => [])));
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

const pad = (s: string, width: number) => s + " ".repeat(Math.max(0, width - Bun.stringWidth(s)));

/** A header line, then one per entry. Path, window and pane come first, for the preview and the choice. */
export function format(all: Entry[]): string {
  const column = (cells: string[], max: number) => Math.min(max, Math.max(...cells.map((c) => Bun.stringWidth(c))));
  const project = column(["PROJECT", ...all.map((e) => e.project)], 24);
  const label = column(["WORKTREE", ...all.map((e) => e.label)], 64);
  const line = (cells: string[]) => cells.join("  ");
  const header = line([
    ...[pad("STATUS", 9), pad("PROJECT", project), pad("WORKTREE", label)],
    ...[pad("CHANGES", 11), "AGE"],
  ]);
  const rows = all.map((e) => {
    const s = state(e);
    const name = pad(truncate(e.label, label), label);
    const changes = [e.added && fg(green) + `+${e.added}` + RESET, e.removed && fg(red) + `-${e.removed}` + RESET];
    const shown = line([
      s ? fg(s.color) + BOLD + pad(s.text, 9) + RESET : fg(green) + pad(e.current ? "  here" : "", 9) + RESET,
      fg(grey) + pad(truncate(e.project, project), project) + RESET,
      s ? fg(s.color) + BOLD + name + RESET : e.window ? BOLD + name + RESET : fg(grey) + name + RESET,
      pad(changes.filter(Boolean).join(" "), 11),
      fg(grey) + (e.age ?? "") + RESET,
    ]);
    return [e.path, e.window ?? "", e.pane ?? "", shown].join("\t");
  });
  return [`\t\t\t${header}`, ...rows].join("\n");
}

/** Without the trailing blank lines, for `follow` */
const SCREEN = `[ -n {3} ] && tmux capture-pane -ep -t {3} | sed -e :a -e '/^[[:space:]]*$/{$d;N;ba' -e '}'`;

const ACK = join(import.meta.dir, "../../tool/claude/hooks/tmux-agent.sh");

if (import.meta.main) {
  const [pane = process.env.TMUX_PANE ?? "", client] = Bun.argv.slice(2);
  const known = ghqRepos();
  const windows = [...(await listWindows()).values()];
  const cache = new Repos();
  const paths = new Set(windows.flatMap((w) => w.panes.filter((p) => !p.sidebar).map((p) => p.path)));
  const opened = await Promise.all([...paths].map((path) => cache.of(path)));
  const byMain = new Map([...opened, ...(await known)].filter((t) => t.length > 0).map((t) => [t[0].path, t]));
  const repos = [...byMain.values()];
  const origin = pane === "--list" ? client : pane && (await windowOf(pane));
  const all = entries(repos, windows, origin);
  if (pane === "--list") {
    await details(repos, all);
    console.log(format(all));
    process.exit(0);
  }
  // The hook that acknowledges agents in visited windows ignores the ones only passed by
  if (client) await tmux("set", "-g", "@wt_pick_pid", `${process.pid}`);
  const show = `w={2}; tmux switch-client -c ${$.escape(client ?? "")} -t "\${w:-${origin}}"`;
  const fzf = Bun.spawn(
    [
      ...["fzf", "--ansi", "--reverse", "--delimiter=\t", "--with-nth=4", "--header-lines=1", "--cycle"],
      ...["--prompt=  ", "--pointer=▌", "--gutter= ", "--info=inline-right", "--highlight-line", "--no-separator"],
      `--color=light,fg+:-1,bg+:#dcefe6,gutter:-1,pointer:${green},prompt:${green},header:${grey},border:${grey}`,
      "--bind=ctrl-f:page-down,ctrl-b:page-up",
      // In a popup the window itself is behind it
      ...(client ? [] : ["--preview", SCREEN, "--preview-window=down,30%,border-top,follow"]),
      ...(client ? [`--bind=focus:execute-silent:${show}`] : []),
      // Show the rows at once, then swap in the ones with details
      ...["--track", "--id-nth=1,2", `--bind=load:unbind(load)+reload-sync(${process.execPath} ${import.meta.path} --list ${$.escape(origin ?? "")})`],
    ],
    {
      stdin: Buffer.from(format(all)),
      stdout: "pipe",
      stderr: "inherit",
      // Runs the preview and the reload
      env: { ...process.env, SHELL: "sh" },
    },
  );
  const [path, window] = (await new Response(fzf.stdout).text()).split("\t");
  if (client && window === undefined) await tmux("switch-client", "-c", client, "-t", origin!);
  if (client) await tmux("set", "-gu", "@wt_pick_pid");
  if (window === undefined) process.exit(0);
  const to = await go({ path, window: window || undefined }, pane, client);
  if (client) await $`${ACK} ack ${to}`.quiet().nothrow();
}
