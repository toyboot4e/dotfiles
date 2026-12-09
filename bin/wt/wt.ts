#!/usr/bin/env bun
// Worktrees live in a `<repo>-ws/` sibling of the main checkout: nested inside it,
// agents climb up into the main tree; under the ghq root, `ghq list` still finds them.
// Untracked files matching the repo-local `wt.copy` patterns (gitignore syntax, e.g.
// `git config --add wt.copy .envrc`) are copied from the main checkout into new worktrees.
// Stdout carries only the directory for the fish `wt` wrapper to cd into; messages go to stderr.

import { $ } from "bun";
import { existsSync, mkdirSync, readFileSync, realpathSync, rmSync, statSync } from "node:fs";
import { basename, dirname, join, resolve } from "node:path";

const USAGE = `usage:
  wt                    pick a worktree and cd to it
  wt <branch> [start]   cd to the branch's worktree or create one; a new branch starts from start, default main's HEAD
  wt -d|-D [target]     delete a worktree by branch, folder or path, or pick one; -D also force-deletes its branch
  wt -s [-a]            list newer wt.copy files in main, then on y copy them into this worktree, or every worktree
  wt -u                 list this worktree's newer wt.copy files, then on y upload them to main and every other worktree`;

type Worktree = { path: string; branch: string };

class Fail extends Error {}

const say = (msg: string) => console.error(`wt: ${msg}`);
const lines = (s: string) => s.split("\n").filter(Boolean);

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

async function worktrees(): Promise<Worktree[]> {
  const r = await $`git worktree list --porcelain`.quiet().nothrow();
  if (r.exitCode !== 0) throw new Fail("not in a git repository");
  const list: Worktree[] = [];
  for (const line of lines(r.stdout.toString())) {
    if (line.startsWith("worktree ")) list.push({ path: line.slice(9), branch: "" });
    else if (line.startsWith("branch refs/heads/")) list.at(-1)!.branch = line.slice(18);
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

async function copyable(main: string, dir: string): Promise<string[]> {
  const patterns = lines((await $`git -C ${main} config --local --get-all wt.copy`.quiet().nothrow()).stdout.toString());
  if (patterns.length === 0) return [];
  return lines(await git(dir, "ls-files", "--others", "--ignored", ...patterns.map((p) => `--exclude=${p}`)));
}

type Copy = { file: string; src: string; dest: string; to: string };

// Plans only older copies, so an edit is never lost to a stale file
async function plan(main: string, from: string, to: string): Promise<Copy[]> {
  const copies: Copy[] = [];
  for (const file of await copyable(main, from)) {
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

async function confirm(main: string, from: string, copies: Copy[]): Promise<boolean> {
  if (copies.length === 0) return false;
  const short = (p: string) => p.replace(dirname(main) + "/", "");
  for (const to of new Set(copies.map((c) => c.to))) {
    console.error(`${short(from)} -> ${short(to)}`);
    for (const c of copies) if (c.to === to) console.error(`  ${c.file}`);
  }
  process.stderr.write(`wt: copy ${copies.length} file${copies.length === 1 ? "" : "s"}? [y/N] `);
  let answer = "";
  for await (const line of console) {
    answer = line;
    break;
  }
  if (/^y(es)?$/i.test(answer.trim())) return true;
  say("aborted");
  return false;
}

async function transfer(main: string, from: string, targets: string[]) {
  const copies: Copy[] = [];
  for (const to of targets) copies.push(...(await plan(main, from, to)));
  if (await confirm(main, from, copies)) await apply(copies);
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
  } else if (start.length === 0 && (await git(main, "for-each-ref", "--count=1", `refs/remotes/*/${branch}`)).trim()) {
    // git DWIMs this into a local branch tracking <remote>/<branch>
    ok = await run("git", "-C", main, "worktree", "add", dir, branch);
  } else {
    ok = await run("git", "-C", main, "worktree", "add", "-b", branch, dir, ...start);
  }
  if (!ok) throw new Fail("");
  await apply(await plan(main, main, dir));
  return dir;
}

// Copies block `git worktree remove` as untracked files; only those identical to main's are safe to drop
async function dropCopies(main: string, dir: string) {
  const copies = await copyable(main, dir);
  for (const file of copies) {
    const original = join(main, file);
    if (!existsSync(original) || !readFileSync(original).equals(readFileSync(join(dir, file)))) {
      throw new Fail(`${join(dir, file)} differs from main's (wt -u keeps it, wt -D drops it)`);
    }
  }
  const dirty = lines(await git(dir, "status", "--porcelain", "--untracked-files=all"))
    .map((l) => l.slice(3))
    .filter((f) => !copies.includes(f));
  if (dirty.length > 0) throw new Fail(`${dir} has changes (wt -D to delete anyway):\n${dirty.join("\n")}`);
  for (const file of copies) rmSync(join(dir, file));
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

  if (!force) await dropCopies(main, tree.path);
  const cwd = process.cwd();
  const inside = cwd === tree.path || cwd.startsWith(tree.path + "/");
  if (inside) process.chdir(main);
  if (!(await run("git", "-C", main, "worktree", "remove", ...(force ? ["--force"] : []), tree.path))) throw new Fail("");
  say(`removed ${tree.path}`);
  if (tree.branch) {
    if (force) await run("git", "-C", main, "branch", "-D", tree.branch);
    else if (await gitOk(main, "branch", "-d", tree.branch)) say(`deleted branch ${tree.branch}`);
    else say(`kept branch ${tree.branch} (not merged; wt -D to delete)`);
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

  switch (cmd) {
    case undefined:
      return (await pick("> ", main, trees)).path;
    case "--linked":
      for (const t of linked) console.log(`${t.branch || basename(t.path)}\t${t.path}`);
      return;
    case "-d":
    case "-D":
      return remove(cmd === "-D", rest[0], trees);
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

try {
  const dir = await wt(Bun.argv.slice(2));
  if (dir) console.log(dir);
} catch (e) {
  if (!(e instanceof Fail)) throw e;
  if (e.message) say(e.message);
  process.exit(1);
}
