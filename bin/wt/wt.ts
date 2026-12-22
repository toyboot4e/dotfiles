#!/usr/bin/env bun
// Worktrees live in a `<repo>-ws/` sibling of the main checkout: nested inside it,
// agents climb up into the main tree; under the ghq root, `ghq list` still finds them.
// Untracked files matching the repo-local `wt.copy` patterns (gitignore syntax, e.g.
// `git config --add wt.copy .envrc`) are copied from the main checkout into new worktrees,
// and wt adds the patterns to info/exclude, which every worktree shares, so git ignores the copies.
// Stdout carries only the directory for the fish `wt` wrapper to cd into; messages go to stderr.

import { $ } from "bun";
import { spawn } from "node:child_process";
import { appendFileSync, existsSync, mkdirSync, readFileSync, realpathSync, renameSync, rmSync, statSync } from "node:fs";
import { basename, dirname, join, resolve } from "node:path";
import { fetchPrs } from "./prs";

const USAGE = `usage:
  wt                    pick a worktree and cd to it
  wt <branch> [start]   cd to the branch's worktree or create one; a new branch starts from start, default the later of origin's HEAD and its local branch
  wt -d|-D [target]     delete a worktree by branch, folder or path, or pick one; -d lists changes and wt.copy files
                        that differ from main's and drops them on y, -D drops them unasked and force-deletes the branch
  wt -m [-d|-a]         list the worktrees whose pull request is merged; -d picks which to delete, -a deletes them all on y;
                        ones with changes, unmerged commits or an open tmux pane are only listed
  wt -s [-a]            list newer wt.copy files in main, then on y copy them into this worktree, or every worktree
  wt -u                 list this worktree's newer wt.copy files, then on y upload them to main and every other worktree`;

export type Worktree = { path: string; branch: string; locked: boolean };

class Fail extends Error {}

const say = (msg: string) => console.error(`wt: ${msg}`);
const lines = (s: string) => s.split("\n").filter(Boolean);
const shortRef = (ref: string) => ref.replace(/^refs\/(heads|remotes)\//, "");

async function git(cwd: string, ...args: string[]): Promise<string> {
  const r = await $`git -C ${cwd} ${args}`.quiet().nothrow();
  if (r.exitCode !== 0) throw new Fail(r.stderr.toString().trim());
  return r.stdout.toString();
}

async function gitOk(cwd: string, ...args: string[]): Promise<boolean> {
  return (await $`git -C ${cwd} ${args}`.quiet().nothrow()).exitCode === 0;
}

async function run(...cmd: string[]): Promise<boolean> {
  const p = Bun.spawn(cmd, { stdin: "inherit", stdout: "pipe", stderr: "inherit" });
  const out = await new Response(p.stdout).text();
  if (out) process.stderr.write(out);
  return (await p.exited) === 0;
}

export async function worktrees(cwd = "."): Promise<Worktree[]> {
  const r = await $`git -C ${cwd} worktree list --porcelain`.quiet().nothrow();
  if (r.exitCode !== 0) throw new Fail("not in a git repository");
  const list: Worktree[] = [];
  for (const line of lines(r.stdout.toString())) {
    if (line.startsWith("worktree ")) list.push({ path: line.slice(9), branch: "", locked: false });
    else if (line.startsWith("branch refs/heads/")) list.at(-1)!.branch = line.slice(18);
    else if (line === "locked" || line.startsWith("locked ")) list.at(-1)!.locked = true;
  }
  return list;
}

async function current(trees: Worktree[]): Promise<Worktree> {
  const top = (await $`git rev-parse --show-toplevel`.quiet().nothrow()).stdout.toString().trim();
  const tree = trees.slice(1).find((t) => t.path === top);
  if (!tree) throw new Fail("not in a linked worktree (wt -s -a syncs all)");
  return tree;
}

async function pick(prompt: string, main: string, trees: Worktree[]): Promise<Worktree> {
  const parent = dirname(main) + "/";
  const fzf = Bun.spawn(
    [
      "fzf",
      "--layout=reverse",
      "--delimiter=\t",
      "--with-nth=1",
      `--prompt=${prompt}`,
      "--preview",
      "git -C {2} status -sb; echo; git -C {2} log --oneline --color=always -15",
    ],
    { stdin: "pipe", stdout: "pipe", stderr: "inherit" },
  );
  fzf.stdin.write(trees.map((t) => `${t.path.replace(parent, "")}\t${t.path}\n`).join(""));
  fzf.stdin.end();
  const picked = (await new Response(fzf.stdout).text()).trim().split("\t")[1];
  await fzf.exited;
  const tree = trees.find((t) => t.path === picked);
  if (!tree) throw new Fail("");
  return tree;
}

async function copyPatterns(main: string): Promise<string[]> {
  return lines((await $`git -C ${main} config --local --get-all wt.copy`.quiet().nothrow()).stdout.toString());
}

async function excludeCopies(main: string) {
  const patterns = await copyPatterns(main);
  if (patterns.length === 0) return;
  const file = (await git(main, "rev-parse", "--path-format=absolute", "--git-path", "info/exclude")).trim();
  const body = existsSync(file) ? readFileSync(file, "utf8") : "";
  const have = new Set(body.split("\n"));
  const missing = patterns.filter((p) => !have.has(p));
  if (missing.length === 0) return;
  mkdirSync(dirname(file), { recursive: true });
  appendFileSync(file, (body && !body.endsWith("\n") ? "\n" : "") + missing.map((p) => `${p}\n`).join(""));
}

// perf: anchored literal patterns become pathspecs so git skips walking ignored trees like node_modules
function pathspecs(patterns: string[]): string[] {
  const specs: string[] = [];
  for (const p of patterns) {
    const path = p.replace(/^\//, "").replace(/\/$/, "");
    if (/[*?[\\!]/.test(p) || !p.slice(0, -1).includes("/") || path === "") return [];
    specs.push(`:(top,literal)${path}`);
  }
  return specs;
}

async function copyable(patterns: string[], dir: string): Promise<string[]> {
  if (patterns.length === 0) return [];
  const excludes = patterns.map((p) => `--exclude=${p}`);
  const specs = pathspecs(patterns);
  return lines(await git(dir, "ls-files", "--others", "--ignored", ...excludes, ...(specs.length ? ["--", ...specs] : [])));
}

type Copy = { file: string; src: string; dest: string; to: string };

// Plans only older copies, so an edit is never lost to a stale file
function plan(files: string[], from: string, to: string): Copy[] {
  const copies: Copy[] = [];
  for (const file of files) {
    const src = join(from, file);
    const dest = join(to, file);
    if (existsSync(dest)) {
      const srcTime = statSync(src, { bigint: true }).mtimeNs;
      const destTime = statSync(dest, { bigint: true }).mtimeNs;
      if (destTime > srcTime) say(`kept ${dest} (newer than ${src})`);
      if (srcTime <= destTime) continue;
    }
    copies.push({ file, src, dest, to });
  }
  return copies;
}

async function apply(copies: Copy[]) {
  for (const { file, src, dest, to } of copies) {
    mkdirSync(dirname(dest), { recursive: true });
    if (!(await run("cp", "-p", src, dest))) continue;
    say(`copied ${file} to ${to}`);
    if (basename(file) === ".envrc" && Bun.which("direnv")) await run("direnv", "allow", dest);
  }
}

const plural = (n: number) => `${n} file${n === 1 ? "" : "s"}`;
const short = (main: string, p: string) => p.replace(dirname(main) + "/", "");

async function ask(question: string): Promise<boolean> {
  process.stderr.write(`wt: ${question} [y/N] `);
  let answer = "";
  for await (const line of console) {
    answer = line;
    break;
  }
  if (/^y(es)?$/i.test(answer.trim())) return true;
  say("aborted");
  return false;
}

async function confirm(main: string, from: string, copies: Copy[]): Promise<boolean> {
  if (copies.length === 0) return false;
  for (const to of new Set(copies.map((c) => c.to))) {
    console.error(`${short(main, from)} -> ${short(main, to)}`);
    for (const c of copies) if (c.to === to) console.error(`  ${c.file}`);
  }
  return ask(`copy ${plural(copies.length)}?`);
}

async function transfer(main: string, from: string, targets: string[]) {
  const files = await copyable(await copyPatterns(main), from);
  const copies = targets.flatMap((to) => plan(files, from, to));
  if (await confirm(main, from, copies)) await apply(copies);
}

type Start = { from: string; args: string[] };

async function defaultStart(main: string): Promise<Start> {
  const head = "refs/remotes/origin/HEAD";
  if (!(await gitOk(main, "rev-parse", "--verify", "--quiet", `${head}^{commit}`))) {
    if (await gitOk(main, "config", "--get", "remote.origin.url")) {
      say("origin/HEAD is not set, starting from main's HEAD (git remote set-head origin -a sets it)");
    }
    return { from: (await git(main, "branch", "--show-current")).trim() || "detached HEAD", args: [] };
  }
  const origin = (await git(main, "for-each-ref", "--format=%(symref)", head)).trim() || head;
  const ref = await later(main, origin, origin.replace("refs/remotes/origin/", "refs/heads/"));
  // --no-track: otherwise the new branch's upstream would be origin's default branch
  return { from: shortRef(ref), args: ["--no-track", ref] };
}

// The remote branch git DWIMs a bare branch name into; undefined when several remotes have it and none is the default
async function remoteBranch(main: string, branch: string): Promise<{ found: boolean; from?: string }> {
  const refs = lines(await git(main, "for-each-ref", "--format=%(refname)", `refs/remotes/*/${branch}`)).map(shortRef);
  if (refs.length < 2) return { found: refs.length > 0, from: refs[0] };
  const remote = (await $`git -C ${main} config --get checkout.defaultRemote`.quiet().nothrow()).stdout.toString().trim();
  return { found: true, from: refs.find((r) => r === `${remote}/${branch}`) };
}

// -q drops git's own "Preparing worktree" line, which lacks the start point, and "HEAD is now at" with it
async function addNew(main: string, branch: string, from: string, args: string[]): Promise<boolean> {
  console.error(`Preparing worktree (new branch '${branch}' from ${from})`);
  if (!(await run("git", "-C", main, "worktree", "add", "-q", ...args))) return false;
  return run("git", "-C", main, "for-each-ref", "--format=HEAD is now at %(objectname:short) %(subject)", `refs/heads/${branch}`);
}

async function later(main: string, origin: string, local: string): Promise<string> {
  if (!(await gitOk(main, "show-ref", "--verify", "--quiet", local))) return origin;
  if (await gitOk(main, "merge-base", "--is-ancestor", local, origin)) return origin;
  if (await gitOk(main, "merge-base", "--is-ancestor", origin, local)) return local;
  const time = async (ref: string) => Number(await git(main, "log", "-1", "--format=%ct", ref));
  const ref = (await time(local)) > (await time(origin)) ? local : origin;
  say(`local and origin have diverged, starting from the newer ${shortRef(ref)}`);
  return ref;
}

async function create(branch: string, start: string[], trees: Worktree[]): Promise<string> {
  const main = trees[0].path;
  const dir = `${main}-ws/${branch.replaceAll("/", "-")}`;
  const existing = trees.find((t) => t.branch === branch) ?? trees.find((t) => t.path === dir);
  if (existing) {
    if (start.length > 0) throw new Fail(`${existing.path} already exists; drop the start point to cd there`);
    if (existing.branch !== branch) say(`${existing.path} is on ${existing.branch || "a detached HEAD"}, not ${branch}`);
    return existing.path;
  }
  let ok: boolean;
  if (await gitOk(main, "show-ref", "--verify", "--quiet", `refs/heads/${branch}`)) {
    if (start.length > 0) throw new Fail(`branch ${branch} already exists; drop the start point to check it out`);
    ok = await run("git", "-C", main, "worktree", "add", dir, branch);
  } else {
    const remote = start.length === 0 ? await remoteBranch(main, branch) : { found: false };
    if (remote.from) {
      // git DWIMs this into a local branch tracking <remote>/<branch>
      ok = await addNew(main, branch, remote.from, [dir, branch]);
    } else if (remote.found) {
      ok = await run("git", "-C", main, "worktree", "add", dir, branch);
    } else {
      const { from, args } = start.length > 0 ? { from: start.join(" "), args: start } : await defaultStart(main);
      ok = await addNew(main, branch, from, ["-b", branch, dir, ...args]);
    }
  }
  if (!ok) throw new Fail("");
  await apply(plan(await copyable(await copyPatterns(main), main), main, dir));
  return dir;
}

async function inspect(main: string, dir: string) {
  const copies = await copyable(await copyPatterns(main), dir);
  const dirty = lines(await git(dir, "status", "--porcelain", "--untracked-files=all", "--ignore-submodules=none"))
    .filter((l) => !copies.includes(l.slice(3)));
  const differing = copies.filter((file) => {
    const original = join(main, file);
    return !existsSync(original) || !readFileSync(original).equals(readFileSync(join(dir, file)));
  });
  return { copies, dirty, differing };
}

// Changes and copies differing from main's are listed and dropped only on y; copies block `git worktree remove`
// as untracked files, so they are deleted here. Returns whether the remove must be forced past the changes
async function dropChanges(main: string, dir: string): Promise<boolean> {
  const { copies, dirty, differing } = await inspect(main, dir);
  if (dirty.length > 0) {
    console.error(`${short(main, dir)} has changes`);
    for (const line of dirty) console.error(`  ${line}`);
  }
  if (differing.length > 0) {
    console.error(`${short(main, dir)} has wt.copy files that differ from ${short(main, main)} (wt -u uploads)`);
    for (const file of differing) console.error(`  ${file}${existsSync(join(main, file)) ? "" : " (not in main)"}`);
  }
  const n = dirty.length + differing.length;
  if (n > 0 && !(await ask(`drop ${n} change${n === 1 ? "" : "s"} and delete the worktree?`))) throw new Fail("");
  for (const file of copies) rmSync(join(dir, file));
  return dirty.length > 0;
}

// perf: rm of a worktree with node_modules and .venv takes tens of seconds, so the folder is renamed
// into a trash folder and deleted in the background once git has dropped the worktree
async function unregister(main: string, tree: Worktree, force: boolean) {
  const trash = `${main}-ws/.trash`;
  const parked = join(trash, `${basename(tree.path)}-${process.pid}-${Date.now()}`);
  try {
    mkdirSync(trash, { recursive: true });
    renameSync(tree.path, parked);
  } catch {
    if (!(await run("git", "-C", main, "worktree", "remove", ...(force ? ["--force"] : []), tree.path))) throw new Fail("");
    return;
  }
  // The folder is already gone, so --force only skips git's cleanliness check, which dropChanges ran unless -D
  if (!(await run("git", "-C", main, "worktree", "remove", "--force", tree.path))) {
    renameSync(parked, tree.path);
    throw new Fail("");
  }
  spawn("rm", ["-rf", parked], { detached: true, stdio: "ignore" }).unref();
}

async function remove(force: boolean, target: string | undefined, trees: Worktree[]): Promise<string | undefined> {
  const main = trees[0].path;
  const linked = trees.slice(1);
  let tree: Worktree | undefined;
  if (target !== undefined) {
    const name = target.replace(/\/+$/, "");
    const abs = existsSync(name) ? realpathSync(name) : resolve(name);
    tree =
      linked.find((t) => t.branch === name || basename(t.path) === name) ??
      linked.find((t) => abs === t.path || abs.startsWith(t.path + "/"));
    if (!tree) throw new Fail(`no linked worktree matches '${target}'`);
  } else {
    if (linked.length === 0) throw new Fail("no linked worktrees");
    tree = await pick("delete> ", main, linked);
  }

  if (tree.locked) throw new Fail(`${tree.path} is locked (git worktree unlock it first)`);
  const dirty = force || (await dropChanges(main, tree.path));
  const cwd = process.cwd();
  const inside = cwd === tree.path || cwd.startsWith(tree.path + "/");
  if (inside) process.chdir(main);
  await unregister(main, tree, dirty);
  say(`removed ${tree.path}`);
  if (tree.branch) {
    if (force) await run("git", "-C", main, "branch", "-D", tree.branch);
    else if (await gitOk(main, "branch", "-d", tree.branch)) say(`deleted branch ${tree.branch}`);
    else say(`kept branch ${tree.branch} (not merged; wt -D to delete)`);
  }
  return inside ? main : undefined;
}

type Merged = { tree: Worktree; pr: number; blockers: string[] };

/** The linked worktrees whose pull request is merged, and what speaks against deleting each unasked. */
async function merged(main: string, linked: Worktree[]): Promise<Merged[]> {
  const [prs] = await fetchPrs([{ path: main, branches: linked.map((t) => t.branch).filter(Boolean) }]).catch((e) => {
    throw new Fail(e.message);
  });
  const panes = lines((await $`tmux list-panes -a -F ${"#{pane_current_path}"}`.quiet().nothrow()).stdout.toString());
  const found = linked.map(async (tree) => {
    const pr = prs.get(tree.branch);
    if (pr?.state !== "MERGED") return [];
    const { dirty, differing } = await inspect(main, tree.path);
    const n = dirty.length + differing.length;
    const head = (await git(tree.path, "rev-parse", "HEAD")).trim();
    const pushed = head === pr.head || (await gitOk(main, "merge-base", "--is-ancestor", head, pr.head));
    const blockers = [
      n > 0 && `${n} change${n === 1 ? "" : "s"}`,
      !pushed && "commits not in the pull request",
      panes.some((p) => p === tree.path || p.startsWith(`${tree.path}/`)) && "open in tmux",
      tree.locked && "locked",
    ].filter((b) => b !== false);
    return [{ tree, pr: pr.number, blockers }];
  });
  return (await Promise.all(found)).flat();
}

async function pickMerged(main: string, all: Merged[]): Promise<Merged[]> {
  const fzf = Bun.spawn(
    [
      ...["fzf", "--multi", "--layout=reverse", "--delimiter=\t", "--with-nth=2..", "--prompt=delete> "],
      ...["--bind=load:select-all", "--header=Tab: keep or delete  Enter: delete the marked ones"],
      ...["--preview", "git -C {1} log --oneline --color=always -15"],
    ],
    { stdin: "pipe", stdout: "pipe", stderr: "inherit" },
  );
  fzf.stdin.write(all.map((m) => `${m.tree.path}\t${short(main, m.tree.path)}\t#${m.pr}\n`).join(""));
  fzf.stdin.end();
  const picked = new Set(lines(await new Response(fzf.stdout).text()).map((l) => l.split("\t")[0]));
  return all.filter((m) => picked.has(m.tree.path));
}

async function cleanUp(mode: string | undefined, trees: Worktree[]): Promise<string | undefined> {
  if (mode !== undefined && mode !== "-d" && mode !== "-a") throw new Fail(`unknown option ${mode}\n${USAGE}`);
  const main = trees[0].path;
  const all = await merged(main, trees.slice(1));
  if (all.length === 0) {
    say("no worktree has a merged pull request");
    return;
  }
  const ready = all.filter((m) => m.blockers.length === 0);
  const width = Math.max(...all.map((m) => short(main, m.tree.path).length));
  for (const m of [...ready, ...all.filter((m) => m.blockers.length > 0)]) {
    const why = m.blockers.length > 0 ? `  kept: ${m.blockers.join(", ")}` : "";
    console.error(`${short(main, m.tree.path).padEnd(width)}  #${m.pr}${why}`);
  }
  if (mode === undefined) return;
  if (ready.length === 0) throw new Fail("none can be deleted safely (wt -d deletes one)");
  if (mode === "-a" && !(await ask(`delete ${ready.length} worktree${ready.length === 1 ? "" : "s"} and branches?`)))
    throw new Fail("");
  const chosen = mode === "-a" ? ready : await pickMerged(main, ready);
  const cwd = process.cwd();
  const inside = chosen.some(({ tree }) => cwd === tree.path || cwd.startsWith(`${tree.path}/`));
  if (inside) process.chdir(main);
  for (const { tree } of chosen) {
    // They equal main's
    for (const file of (await inspect(main, tree.path)).copies) rmSync(join(tree.path, file));
    await unregister(main, tree, false);
    // Not -d: git does not see a squashed branch as merged
    await git(main, "branch", "-D", tree.branch);
    say(`removed ${tree.path} and its branch`);
  }
  return inside ? main : undefined;
}

async function wt(argv: string[]): Promise<string | undefined> {
  const [cmd, ...rest] = argv;
  if (cmd === "-h" || cmd === "--help") {
    console.error(USAGE);
    return;
  }
  const trees = await worktrees();
  const main = trees[0].path;
  const linked = trees.slice(1);
  if (cmd === "-s" || cmd === "-u" || (cmd !== undefined && !cmd.startsWith("-"))) await excludeCopies(main);

  switch (cmd) {
    case undefined:
      return (await pick("> ", main, trees)).path;
    case "--linked":
      for (const t of linked) console.log(`${t.branch || basename(t.path)}\t${t.path}`);
      return;
    case "-d":
    case "-D":
      return remove(cmd === "-D", rest[0], trees);
    case "-m":
      return cleanUp(rest[0], trees);
    case "-s":
      await transfer(main, main, (rest[0] === "-a" ? linked : [await current(trees)]).map((t) => t.path));
      return;
    case "-u": {
      const here = await current(trees);
      await transfer(main, here.path, [main, ...linked.filter((t) => t !== here).map((t) => t.path)]);
      return;
    }
    default:
      if (cmd.startsWith("-")) throw new Fail(`unknown option ${cmd}\n${USAGE}`);
      return create(cmd, rest, trees);
  }
}

if (import.meta.main) {
  try {
    const dir = await wt(Bun.argv.slice(2));
    if (dir) console.log(dir);
  } catch (e) {
    if (!(e instanceof Fail)) throw e;
    if (e.message) say(e.message);
    process.exit(1);
  }
}
