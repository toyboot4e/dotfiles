import { afterAll, beforeAll, expect, test } from "bun:test";
import { mkdirSync, mkdtempSync, readFileSync, realpathSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { entries, format, reloading, shortAge } from "./pick";
import { type Cell, cleanSave, draw, fit, label, owner, proportion, readWorktrees, rearrange, type Pane, type Row, seen, type Window, without } from "./sidebar";

const pane = (I: string, x: number, w: number, y = 0, h = 20): Cell => ({ t: "p", x, y, w, h, I });
const plain = (s: string) => Bun.stripANSI(s.replace(/\x1b\[\?\d+[hl]/g, "")).split("\r\n");

test("proportion fills the total and keeps every size positive", () => {
  expect(proportion([50, 50], 81)).toEqual([40, 40]);
  expect(proportion([1, 200], 12).reduce((a, b) => a + b, 0)).toBe(11);
  expect(Math.min(...proportion([1, 200], 12))).toBe(1);
});

test("fit restores the sidebar's width and scales the other columns", () => {
  const L: Cell = { t: "h", x: 0, y: 0, w: 120, h: 20, c: [pane("%0", 0, 20), pane("%1", 21, 20), pane("%2", 42, 78)] };
  const next = fit({ V: 2, L }, "%2", 30)!;
  expect(next.L.c!.map((c) => [c.x, c.w])).toEqual([[0, 44], [45, 44], [90, 30]]);
  expect(fit({ V: 2, L }, "%0", 30)).toBeNull();
});

test("without collapses a split left with one child", () => {
  const stack: Cell = { t: "v", x: 0, y: 0, w: 89, h: 21, c: [pane("%0", 0, 89, 0, 10), pane("%1", 0, 89, 11, 10)] };
  const L: Cell = { t: "h", x: 0, y: 0, w: 120, h: 21, c: [stack, pane("%2", 90, 30, 0, 21)] };
  const next = without({ V: 2, L }, "%2")!;
  expect(next.L.t).toBe("v");
  expect(next.L.c!.map((c) => c.w)).toEqual([120, 120]);
});

test("label and owner go by path", () => {
  expect(label("/g/repo", "/g/repo-ws/feat/a")).toBe("feat/a");
  expect(label("/g/repo", "/elsewhere/x")).toBe("x");
  const trees = ["/g/repo", "/g/repo/nested", "/g/repo-ws/a"].map((path) => ({ path, branch: "", locked: false }));
  expect(owner(trees, "/g/repo/nested/src")?.path).toBe("/g/repo/nested");
  expect(owner(trees, "/g/repo-ws/ab")).toBeUndefined();
});

const row = (label: string, window?: string, agents: string[] = []): Row => ({ label, path: `/${label}`, window, agents });

test("draw expands the current project and keeps the open rows of the others", () => {
  const projects = [
    { name: "big", rows: [row("big"), row("open", "@1", ["busy"]), row("idle")] },
    { name: "dots", rows: [row("dots", "@2")] },
    { name: "hobby", rows: [row("hobby", "@3", ["wait"])] },
  ];
  const others = [{ label: "logs", path: "", window: "@4", agents: [] }];
  const lines = (current: string) =>
    plain(draw(projects, others, { width: 12, height: 20 }, current).text).map((l) => l.trimEnd());
  expect(lines("/dots\t@2")).toEqual([" big", "  open    ●", "", " dots", " hobby    !", "", " other", "  logs"]);
  expect(lines("/open\t@1")).toEqual([" big", "  open    ●", "  idle", "", " dots", " hobby    !", "", " other", "  logs"]);
  const { targets } = draw(projects, others, { width: 12, height: 20 }, "/dots\t@2");
  expect(targets[1]).toEqual({ path: "/open", window: "@1", section: 0 });
  expect(targets[2]).toBeNull();
  expect(targets[7]).toEqual({ path: "", window: "@4", section: 3 });
});

test("rearrange goes by the state of the agents, then by the latest report", () => {
  const projects = [
    { name: "a", rows: [row("a", "@1"), row("a-idle"), row("a-old", "@2"), row("a-new", "@3"), row("a-busy", "@4", ["busy"])] },
    { name: "b", rows: [row("b", "@5"), row("b-done", "@6", ["done"]), row("b-wait", "@7", ["busy", "wait"])] },
    { name: "c", rows: [row("c", "@8")] },
    { name: "d", rows: [row("d", "@9")] },
  ];
  projects[0].rows[3].at = 5;
  projects[3].rows[0].at = 1;
  const sorted = rearrange(projects, [row("x", "@10"), row("y", "@11", ["done"])]);
  expect(sorted.projects.map((p) => p.rows.map((r) => r.label))).toEqual([
    ["b", "b-wait", "b-done"],
    ["a", "a-busy", "a-new", "a-old", "a-idle"],
    ["d"],
    ["c"],
  ]);
  expect(sorted.others.map((r) => r.label)).toEqual(["y", "x"]);
});

test("draw drops idle rows first when there is no room", () => {
  const idle = ["a", "b", "c", "d"].map((l) => row(l));
  const projects = [{ name: "big", rows: [row("big", "@1"), ...idle] }, { name: "dots", rows: [row("dots", "@2")] }];
  const { text } = draw(projects, [], { width: 12, height: 6 }, "/big\t@1");
  expect(plain(text).map((l) => l.trimEnd())).toEqual([" big", "  a", "  b", "  +2 more", "", " dots"]);
});

test("entries put waiting agents first and unopened repositories last", () => {
  const repo = (...paths: string[]) => paths.map((path) => ({ path, branch: "", locked: false }));
  const at = (id: string, path: string, agent = "", agentAt = 0) => {
    const panes = [{ id, window: `@${id}`, path, agent, agentAt } as Pane];
    return { id: `@${id}`, name: `w${id}`, panes } as Window;
  };
  const all = entries(
    [repo("/g/closed"), repo("/g/r", "/g/r-ws/idle", "/g/r-ws/wait")],
    [at("1", "/g/r"), at("2", "/g/r-ws/wait/src", "wait"), at("3", "/tmp")],
  );
  expect(all.map((e) => [e.project, e.label, e.pane])).toEqual([
    ["r", "wait", "2"],
    ["r", "r", "1"],
    ["other", "w3", "3"],
    ["r", "idle", undefined],
    ["closed", "closed", undefined],
  ]);
  const windows = [at("1", "/g/r"), at("2", "/g/r", "wait"), at("3", "/tmp")];
  const top = (from: string) => entries([repo("/g/r")], windows, from).map((e) => [e.label, e.window])[0];
  expect(top("@2")).toEqual(["r", "@2"]);
  expect(top("@3")).toEqual(["w3", "@3"]);
  const reported = [at("1", "/a", "", 1), at("2", "/b", "", 2), at("3", "/c", "done", 3), at("4", "/d", "done", 4)];
  expect(entries([], reported).map((e) => e.window)).toEqual(["@4", "@3", "@2", "@1"]);
  expect(["3 days ago", "11 months ago", ""].map(shortAge)).toEqual(["3d", "11mo", ""]);
});

test("a worktree goes to its own window rather than to one with a stray pane of it", () => {
  const trees = (path: string) => [{ path, branch: "", locked: false }];
  const at = (id: string, ...paths: string[]) =>
    ({ id, name: id, panes: paths.map((path, i) => ({ id: `${id}.${i}`, window: id, path, agent: "", agentAt: 0 })) }) as unknown as Window;
  const windowOf = (label: string, ...windows: Window[]) =>
    entries([trees("/g/a"), trees("/g/b")], windows).find((e) => e.label === label)!.window;
  const [mixed, own] = [at("@stray", "/g/a", "/g/b/src", "/g/a"), at("@own", "/g/b")];
  seen.set("@stray", 2).set("@own", 1);
  expect(windowOf("b", mixed, own)).toBe("@own");
  expect(windowOf("a", mixed, own)).toBe("@stray");
  expect(windowOf("b", mixed)).toBe("@stray");
  seen.set("@recent", 3);
  expect(windowOf("b", mixed, own, at("@recent", "/g/b"))).toBe("@recent");
});

test("entries with the same state go by the latest news of their agents", () => {
  const trees = ["r", "a", "b", "c", "d"].map((name) => ({ path: `/g/${name}`, branch: "", locked: false }));
  const at = (name: string, agent: string, agentAt: number) => {
    const panes = [{ id: name, window: `@${name}`, path: name.length > 1 ? "/tmp" : `/g/${name}`, agent, agentAt } as Pane];
    return { id: `@${name}`, name, panes } as Window;
  };
  const windows = [at("a", "done", 1), at("b", "done", 3), at("c", "", 2), at("d", "", 4), at("logs", "", 3), at("odd", "done", 2)];
  expect(entries([trees], windows).map((e) => e.label)).toEqual(["b", "odd", "a", "d", "logs", "c", "r"]);
});

test("format names worktrees by branch, or by folder without one", () => {
  const trees = [["/g/r", "main"], ["/g/r-ws/feat-a", "feat/a"], ["/g/r-ws/loose", ""]];
  const rows = format(entries([trees.map(([path, branch]) => ({ path, branch, locked: false }))], []));
  const names = rows.split("\n").map((l) => Bun.stripANSI(l.split("\t")[3]).trim().split(/ +/).at(-1));
  expect(names.slice(1)).toEqual(["main", "feat/a", "loose"]);
});

test("reloading tracks the selected row only if the rows moved", () => {
  const rows = (...ages: string[]) => ages.map((age, i) => `/${i}\t@${i}\t%${i}\t${age}`).join("\n");
  const moved = rows("1m", "2m").split("\n").reverse().join("\n");
  expect(reloading("f", [rows("1m", "2m")], rows("2m", "3m"))).toBe("toggle-track+reload-sync(cat 'f')+toggle-track");
  expect(reloading("f", [rows("1m", "2m"), moved], rows("2m", "3m"))).toBe("reload-sync(cat 'f')");
});

test("cleanSave drops sidebar panes and their column", () => {
  const L: Cell = { t: "h", x: 0, y: 0, w: 120, h: 20, c: [pane("%0", 0, 89), pane("%2", 90, 30)] };
  const save = [
    "pane\ts\t0\t1\t:*\t0\ttitle\t:/x\t1\tfish\t:",
    "pane\ts\t0\t1\t:*\t1\twt-sidebar\t:\t0\t\t:",
    `window\ts\t0\t:name\t1\t:*\t${JSON.stringify({ V: 2, L })}\t:`,
    "",
  ].join("\n");
  const out = cleanSave(save).split("\n");
  expect(out).toHaveLength(3);
  expect(JSON.parse(out[1].split("\t")[6]).L).toEqual(pane("%0", 0, 120));
});

// --------------------------------------------------------------------------------
// Against a tmux server of its own
// --------------------------------------------------------------------------------

const script = join(import.meta.dir, "sidebar.ts");
let root: string;
let env: Record<string, string>;

function sh(...cmd: string[]) {
  const r = Bun.spawnSync(cmd, { cwd: root, env });
  if (r.exitCode !== 0) throw new Error(`${cmd.join(" ")}: ${r.stderr}`);
  return r.stdout.toString().trimEnd();
}
const tmux = (...args: string[]) => sh("tmux", ...args);
const panes = (window: string) =>
  tmux("list-panes", "-t", window, "-F", "#{pane_id} #{@wt_sidebar} #{pane_width} #{pane_active}")
    .split("\n")
    .map((l) => l.split(" "))
    .map(([id, bar, width, active]) => ({ id, bar: bar === "1", width: +width, active: active === "1" }));
const bar = (window: string) => panes(window).find((p) => p.bar);
const screen = (window: string) => tmux("capture-pane", "-p", "-t", bar(window)!.id);

async function until(what: string, ok: () => unknown) {
  for (let i = 0; i < 80; i++) {
    try {
      if (ok()) return;
    } catch {}
    await Bun.sleep(50);
  }
  const log = readFileSync(join(root, "wt-sidebar.log"), "utf8");
  throw new Error(`timed out: ${what}\n${log}\n${screen("one")}`);
}

beforeAll(() => {
  root = realpathSync(mkdtempSync(join(tmpdir(), "wts-")));
  const { TMUX: _, TMUX_PANE: __, ...rest } = process.env as Record<string, string>;
  env = { ...rest, TMUX_TMPDIR: root, TMPDIR: root, GIT_CONFIG_GLOBAL: "/dev/null" };
  sh("git", "init", "-q", "-b", "main", "repo");
  sh("git", "-C", "repo", "-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "--allow-empty", "-m", "i");
  sh("git", "-C", "repo", "worktree", "add", "-q", "../repo-ws/feat-a", "-b", "feat-a");
  sh("git", "-C", "repo", "worktree", "add", "-q", "../repo-ws/feat-b", "-b", "feat-b");
  writeFileSync(join(root, "conf"), "set -g default-shell /bin/sh\n");
  tmux("-f", join(root, "conf"), "new-session", "-d", "-x", "150", "-y", "20", "-s", "t", "-n", "one", "-c", `${root}/repo`);
  tmux("new-window", "-d", "-n", "two", "-c", `${root}/repo-ws/feat-a`);
});

afterAll(() => {
  Bun.spawnSync(["tmux", "kill-server"], { env });
  rmSync(root, { recursive: true, force: true });
});

test("readWorktrees agrees with git", async () => {
  const { worktrees } = await import("./wt");
  sh("git", "-C", "repo", "worktree", "add", "-q", "--detach", "../elsewhere");
  sh("git", "-C", "repo", "worktree", "lock", "../elsewhere");
  const expected = await worktrees(join(root, "repo"));
  expect(expected).toHaveLength(4);
  for (const dir of ["repo", "repo-ws/feat-a", "elsewhere"]) expect(readWorktrees(join(root, dir))).toEqual(expected);
  expect(readWorktrees(root)).toEqual([]);
  sh("git", "-C", "repo", "worktree", "remove", "-f", "-f", "../elsewhere");
});

test("the time of a report outlives its mark", () => {
  const hook = join(import.meta.dir, "../../tool/claude/hooks/tmux-agent.sh");
  const { id } = panes("two")[0];
  const socket = tmux("display", "-p", "#{socket_path},#{pid},0").trim();
  // No chime
  const path = join(root, "quiet");
  mkdirSync(path);
  writeFileSync(join(path, "afplay"), "#!/bin/sh\n", { mode: 0o755 });
  const run = (...args: string[]) => {
    const r = Bun.spawnSync(["bash", hook, ...args], {
      env: { ...env, PATH: `${path}:${env.PATH}`, TMUX: socket, TMUX_PANE: id },
      stdin: new Uint8Array(),
    });
    expect(r.exitCode).toBe(0);
  };
  const read = () => tmux("display", "-p", "-t", id, "#{@agent},#{@agent_at}").trim().split(",");
  const age = (at: string) => tmux("set", "-p", "-t", id, "@agent_at", at);
  run("busy");
  expect(+read()[1]).toBeGreaterThan(1e9);
  age("5");
  run("busy");
  expect(read()).toEqual(["busy", "5"]);
  run("done");
  expect(read()[0]).toBe("done");
  expect(+read()[1]).toBeGreaterThan(1e9);
  age("7");
  run("ack", "two");
  expect(read()).toEqual(["", "7"]);
  tmux("set", "-pu", "-t", id, "@agent_at");
});

test("the sidebar follows windows, repairs itself and leaves no trace", async () => {
  sh(script, "on");
  await until("a sidebar in both windows", () => bar("one")?.width === 30 && bar("two")?.width === 30);
  await until("the rows", () => / repo *\n  feat-a *\n  feat-b/.test(screen("one")));

  const two = panes("two").find((p) => !p.bar)!.id;
  tmux("set", "-p", "-t", two, "@agent", "wait");
  await until("the agent mark", () => /feat-a +!/.test(screen("one")));

  tmux("set", "-g", "@wt_sidebar_click", `${bar("one")!.id} 2 `, ";", "wait-for", "-S", "wt-sidebar");
  await until("a new window for the clicked worktree", () =>
    tmux("list-panes", "-a", "-F", "#{pane_current_path}").includes("/repo-ws/feat-b"),
  );

  tmux("new-window", "-d", "-n", "more", "-c", `${root}/repo-ws/feat-a`);
  await until("a row for each window of a worktree", () => /feat-a two +!\n  feat-a more\n/.test(screen("one")));
  await until("the sidebar of the new window", () => bar("more"));
  tmux("select-pane", "-t", bar("more")!.id);
  await until("the row of this very window selected", () => /  feat-a two.*\n▌ feat-a more/.test(screen("more")));
  tmux("kill-window", "-t", "more");
  await until("one row again", () => /  feat-a +!\n/.test(screen("one")));

  tmux("new-window", "-d", "-n", "three", "-c", root);
  await until("a sidebar in a new window", () => /repo *\n  feat-a.*\n  feat-b *\n\n other\n  three/.test(screen("three")));

  tmux("resize-window", "-t", "one", "-x", "200", "-y", "20");
  await until("the width after a resize", () => bar("one")!.width === 30);

  tmux("resize-pane", "-t", bar("one")!.id, "-x", "40");
  await until("the alternate screen", () => tmux("display", "-p", "-t", bar("one")!.id, "#{alternate_on}") === "1");
  await until("a manual width in every window", () => bar("one")!.width === 40 && bar("two")!.width === 40);
  tmux("resize-pane", "-t", bar("two")!.id, "-x", "30");
  await until("the width back", () => bar("one")!.width === 30 && bar("two")!.width === 30);
  sh(join(import.meta.dir, "../../tool/tmux/bin/tmux_equalize"), "one");
  await Bun.sleep(300);
  expect(bar("one")!.width).toBe(30);

  tmux("select-pane", "-t", bar("one")!.id);
  await until("the selection on the current row", () => /▌repo/.test(screen("one")));
  tmux("send-keys", "-t", bar("one")!.id, "j");
  await until("the selection after j", () => /▌ feat-/.test(screen("one")));
  tmux("send-keys", "-t", bar("one")!.id, "Up");
  await until("the selection after an arrow", () => /▌repo/.test(screen("one")));
  for (const [down, up] of [["C-f", "C-b"], ["C-d", "C-u"]]) {
    tmux("send-keys", "-t", bar("one")!.id, down);
    await until(`the selection after ${down}`, () => !/▌repo/.test(screen("one")) && /▌/.test(screen("one")));
    tmux("send-keys", "-t", bar("one")!.id, up);
    await until(`the selection after ${up}`, () => /▌repo/.test(screen("one")));
  }
  tmux("send-keys", "-t", bar("one")!.id, "l");
  await until("the selection in the next project", () => /▌ three/.test(screen("one")));
  tmux("send-keys", "-t", bar("one")!.id, "Left");
  await until("the selection back", () => !/▌ three/.test(screen("one")) && /▌/.test(screen("one")));
  tmux("send-keys", "-t", bar("one")!.id, "q");
  await until("focus back on the content", () => !bar("one")!.active && !/▌/.test(screen("one")));

  tmux("swap-pane", "-d", "-s", bar("one")!.id, "-t", panes("one").find((p) => !p.bar)!.id);
  await until("the edge after a swap", () => panes("one").at(-1)!.bar && bar("one")!.width === 30);

  tmux("kill-pane", "-t", panes("three").find((p) => !p.bar)!.id);
  await until("no window with only a sidebar", () => !tmux("list-windows", "-F", "#W").includes("three"));

  sh(script, "off");
  await until("no sidebar", () => tmux("list-panes", "-a", "-F", "#{@wt_sidebar}").trim() === "");
  sh(script, "on");
  await until("the sidebar again", () => bar("one") && bar("two"));
  const pid = tmux("show", "-gqv", "@wt_sidebar_pid");
  sh(script, "start");
  expect(tmux("show", "-gqv", "@wt_sidebar_pid")).toBe(pid);
  tmux("set", "-g", "@wt_sidebar_version", "old");
  sh(script, "start");
  await until("a new daemon", () => ![pid, ""].includes(tmux("show", "-gqv", "@wt_sidebar_pid")));
  await until("the sidebar of the new daemon", () => bar("one") && bar("two"));
  sh(script, "off");
  await until("no sidebar", () => !bar("one") && !bar("two"));
  // Uneven columns survive showing and hiding, and so does a focus moved meanwhile
  tmux("split-window", "-h", "-t", "one", "-l", "47", "cat");
  tmux("split-window", "-v", "-t", "one.0", "-l", "5", "cat");
  tmux("select-pane", "-t", "one.0");
  const sizes = () => panes("one").map((p) => p.width);
  const before = sizes();
  sh(script, "on");
  await until("the sidebar over a split window", () => bar("one"));
  const focused = panes("one")[2].id;
  tmux("select-pane", "-t", focused);
  sh(script, "off");
  await until("it gone again", () => !bar("one"));
  expect(sizes()).toEqual(before);
  expect(panes("one").find((p) => p.active)!.id).toBe(focused);
  for (const p of panes("one").slice(1)) tmux("kill-pane", "-t", p.id);
  sh(script, "stop");
  expect(tmux("list-panes", "-a", "-F", "#{@wt_sidebar}").trim()).toBe("");
  expect(tmux("show-hooks", "-g")).not.toContain("wt_sidebar");
  expect(tmux("show", "-g")).not.toContain("wt_sidebar_pid");
  expect(tmux("list-panes", "-t", "one", "-F", "#{pane_width}")).toBe("200");
}, 40000);
