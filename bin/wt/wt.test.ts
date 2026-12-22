import { afterEach, beforeEach, expect, test } from "bun:test";
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readdirSync, readFileSync, realpathSync, rmSync, utimesSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const script = join(import.meta.dir, "wt.ts");
let root: string;
let main: string;
let env: Record<string, string>;

function sh(cwd: string, ...cmd: string[]) {
  const r = Bun.spawnSync(cmd, { cwd, env });
  if (r.exitCode !== 0) throw new Error(`${cmd.join(" ")}: ${r.stderr.toString()}`);
  return r.stdout.toString().trim();
}

function wt(cwd: string, ...args: string[]) {
  return wtIn("", cwd, ...args);
}

function wtIn(input: string, cwd: string, ...args: string[]) {
  const r = Bun.spawnSync([script, ...args], { cwd, env, stdin: Buffer.from(input) });
  return { code: r.exitCode, out: r.stdout.toString().trim(), err: r.stderr.toString() };
}

function write(path: string, body: string, year?: number) {
  writeFileSync(path, body);
  if (year) utimesSync(path, new Date(year, 0, 1), new Date(year, 0, 1));
}

beforeEach(() => {
  root = realpathSync(mkdtempSync(join(tmpdir(), "wt-test-")));
  const bin = join(root, "bin");
  mkdirSync(bin);
  writeFileSync(join(bin, "direnv"), `#!/bin/sh\necho "$@" >> ${root}/direnv.log\n`);
  chmodSync(join(bin, "direnv"), 0o755);
  env = {
    ...(process.env as Record<string, string>),
    PATH: `${bin}:${process.env.PATH}`,
    GIT_CONFIG_GLOBAL: "/dev/null",
    GIT_CONFIG_NOSYSTEM: "1",
    GIT_AUTHOR_NAME: "t",
    GIT_AUTHOR_EMAIL: "t@example.com",
    GIT_COMMITTER_NAME: "t",
    GIT_COMMITTER_EMAIL: "t@example.com",
  };
  main = join(root, "app");
  mkdirSync(main);
  sh(main, "git", "init", "-q", "-b", "main");
  write(join(main, ".gitignore"), ".envrc\n");
  sh(main, "git", "add", ".");
  sh(main, "git", "commit", "-q", "-m", "init");
  sh(main, "git", "commit", "-q", "--allow-empty", "-m", "two");
  for (const p of [".envrc", "Justfile", "conf/*.toml"]) sh(main, "git", "config", "--add", "wt.copy", p);
  write(join(main, ".envrc"), "A=1\n");
  write(join(main, "Justfile"), "r:\n");
  mkdirSync(join(main, "conf"));
  write(join(main, "conf", "local.toml"), "x\n");
  write(join(main, "conf", "other.txt"), "x\n");
});

afterEach(() => rmSync(root, { recursive: true, force: true }));

test("create prints the new worktree and copies wt.copy files", () => {
  const r = wt(main, "feat/a");
  const dir = join(root, "app-ws", "feat-a");
  expect(r.code).toBe(0);
  expect(r.out).toBe(dir);
  expect(readFileSync(join(dir, ".envrc"), "utf8")).toBe("A=1\n");
  expect(existsSync(join(dir, "Justfile"))).toBe(true);
  expect(existsSync(join(dir, "conf", "local.toml"))).toBe(true);
  expect(existsSync(join(dir, "conf", "other.txt"))).toBe(false);
  expect(readFileSync(join(root, "direnv.log"), "utf8")).toBe(`allow ${dir}/.envrc\n`);
});

test("a new branch starts from the given start point", () => {
  const dir = wt(main, "feat/a", "HEAD~1").out;
  expect(sh(dir, "git", "log", "--format=%s", "-1")).toBe("init");
});

function addOrigin() {
  const origin = join(root, "origin.git");
  sh(root, "git", "clone", "-q", "--bare", main, origin);
  sh(main, "git", "remote", "add", "origin", origin);
  sh(main, "git", "fetch", "-q", "origin");
  sh(main, "git", "remote", "set-head", "origin", "main");
}

function commitAt(year: number, subject: string) {
  const date = `${year}-01-01T00:00:00Z`;
  sh(main, "env", `GIT_COMMITTER_DATE=${date}`, "git", "commit", "-q", "--allow-empty", "-m", subject);
}

const subject = (dir: string) => sh(dir, "git", "log", "--format=%s", "-1");

test("a new branch starts from origin's HEAD when local is behind, without tracking it", () => {
  addOrigin();
  sh(main, "git", "reset", "-q", "--hard", "HEAD~1");
  const dir = wt(main, "feat/a").out;
  expect(subject(dir)).toBe("two");
  expect(sh(dir, "git", "for-each-ref", "--format=%(upstream)", "refs/heads/feat/a")).toBe("");
});

test("a new branch starts from the local default branch when it is ahead, whatever main has checked out", () => {
  addOrigin();
  commitAt(2000, "local only");
  sh(main, "git", "switch", "-q", "-c", "topic");
  commitAt(2040, "topic");
  expect(subject(wt(main, "feat/a").out)).toBe("local only");
});

test("a new branch starts from the newer of diverged local and origin", () => {
  commitAt(2030, "origin side");
  addOrigin();
  sh(main, "git", "reset", "-q", "--hard", "HEAD~1");
  commitAt(2020, "older local");
  const older = wt(main, "feat/a");
  expect(subject(older.out)).toBe("origin side");
  expect(older.err).toContain("diverged");
  commitAt(2035, "newer local");
  expect(subject(wt(main, "feat/b").out)).toBe("newer local");
});

test("a new branch starts from main's HEAD when origin's HEAD is unknown", () => {
  sh(main, "git", "remote", "add", "origin", join(root, "missing.git"));
  const r = wt(main, "feat/a");
  expect(r.code).toBe(0);
  expect(r.err).toContain("origin/HEAD is not set");
  expect(sh(r.out, "git", "log", "--format=%s", "-1")).toBe("two");
});

test("creating a branch says what it starts from", () => {
  const head = (dir: string) => `HEAD is now at ${sh(dir, "git", "log", "--format=%h %s", "-1")}\n`;
  const expectFrom = (from: string, branch: string, ...start: string[]) => {
    const r = wt(main, branch, ...start);
    expect(r.code).toBe(0);
    expect(r.err).toContain(`Preparing worktree (new branch '${branch}' from ${from})\n${head(r.out)}`);
    expect(r.err.match(/Preparing worktree/g)).toHaveLength(1);
  };
  expectFrom("main", "no-origin");
  expectFrom("HEAD~1", "explicit", "HEAD~1");
  sh(main, "git", "branch", "shared");
  addOrigin();
  sh(main, "git", "branch", "-D", "shared");
  expectFrom("origin/main", "default");
  expectFrom("origin/shared", "shared");
  expect(sh(main, "git", "for-each-ref", "--format=%(upstream:short)", "refs/heads/shared")).toBe("origin/shared");
  commitAt(2040, "local only");
  expectFrom("main", "ahead");
  sh(main, "git", "remote", "set-head", "origin", "-d");
  sh(main, "git", "switch", "-q", "--detach");
  expectFrom("detached HEAD", "detached");
});

test("a start point for an existing branch is an error", () => {
  sh(main, "git", "branch", "old");
  const r = wt(main, "old", "HEAD~1");
  expect(r.code).toBe(1);
  expect(r.out).toBe("");
  expect(r.err).toContain("already exists");
  expect(existsSync(join(root, "app-ws", "old"))).toBe(false);
});

test("create for a branch with a worktree prints that worktree", () => {
  const dir = wt(main, "feat/x").out;
  const again = wt(main, "feat/x");
  expect(again.code).toBe(0);
  expect(again.out).toBe(dir);
  sh(main, "git", "branch", "other");
  sh(dir, "git", "switch", "-q", "other");
  const moved = wt(main, "feat/x");
  expect(moved.out).toBe(dir);
  expect(moved.err).toContain("is on other");
  expect(wt(main, "main").out).toBe(main);
  expect(wt(main, "other", "HEAD~1").code).toBe(1);
});

test("sync copies newer files from main and keeps newer worktree edits", () => {
  const dir = wt(main, "feat/a").out;
  expect(wt(dir, "-s").err).toBe("");
  write(join(main, ".envrc"), "A=2\n", 2030);
  write(join(dir, "Justfile"), "local\n", 2031);
  const r = wtIn("y\n", dir, "-s");
  expect(r.code).toBe(0);
  expect(r.err).toContain("kept");
  expect(r.err).toContain("app -> app-ws/feat-a\n  .envrc\n");
  expect(r.err).toContain("copy 1 file? [y/N]");
  expect(readFileSync(join(dir, ".envrc"), "utf8")).toBe("A=2\n");
  expect(readFileSync(join(dir, "Justfile"), "utf8")).toBe("local\n");
});

test("sync lists the files and copies nothing unless confirmed", () => {
  const a = wt(main, "a").out;
  const b = wt(main, "b").out;
  write(join(main, ".envrc"), "A=2\n", 2030);
  write(join(main, "conf", "new.toml"), "n\n");
  const r = wtIn("n\n", a, "-s", "-a");
  expect(r.code).toBe(0);
  expect(r.err).toContain("app -> app-ws/a\n  .envrc\n  conf/new.toml\n");
  expect(r.err).toContain("app -> app-ws/b\n");
  expect(r.err).toContain("copy 4 files? [y/N]");
  expect(r.err).toContain("aborted");
  for (const dir of [a, b]) {
    expect(readFileSync(join(dir, ".envrc"), "utf8")).toBe("A=1\n");
    expect(existsSync(join(dir, "conf", "new.toml"))).toBe(false);
  }
});

test("sync from the main checkout is refused", () => {
  const r = wt(main, "-s");
  expect(r.code).toBe(1);
  expect(r.err).toContain("not in a linked worktree");
});

test("upload sends newer files to main and the other worktrees", () => {
  const a = wt(main, "a").out;
  const b = wt(main, "b").out;
  write(join(a, ".envrc"), "A=3\n", 2030);
  write(join(a, "conf", "new.toml"), "n\n");
  const r = wtIn("y\n", a, "-u");
  expect(r.code).toBe(0);
  expect(r.err).toContain("app-ws/a -> app\n  .envrc\n  conf/new.toml\n");
  expect(r.err).toContain("app-ws/a -> app-ws/b\n");
  for (const dir of [main, b]) {
    expect(readFileSync(join(dir, ".envrc"), "utf8")).toBe("A=3\n");
    expect(readFileSync(join(dir, "conf", "new.toml"), "utf8")).toBe("n\n");
  }
  expect(wt(a, "-u").err).toBe("");
});

test("delete by branch keeps an unmerged branch", () => {
  const dir = wt(main, "feat/a").out;
  sh(dir, "git", "commit", "-q", "--allow-empty", "-m", "wip");
  const r = wt(main, "-d", "feat/a");
  expect(r.code).toBe(0);
  expect(r.err).toContain("kept branch feat/a");
  expect(existsSync(dir)).toBe(false);
  expect(sh(main, "git", "branch", "--list", "feat/a")).not.toBe("");
});

test("delete from inside by folder name deletes a merged branch and prints main", () => {
  const dir = wt(main, "feat/a").out;
  const r = wt(dir, "-d", "feat-a");
  expect(r.code).toBe(0);
  expect(r.out).toBe(main);
  expect(sh(main, "git", "branch", "--list", "feat/a")).toBe("");
});

test("delete lists a dirty worktree's changes and keeps it unless confirmed or forced by path", () => {
  const dir = wt(main, "feat/a").out;
  write(join(dir, "dirty"), "x");
  const r = wt(main, "-d", "feat/a");
  expect(r.code).toBe(1);
  expect(r.err).toContain("app-ws/feat-a has changes\n  ?? dirty\n");
  expect(r.err).toContain("drop 1 change and delete the worktree? [y/N]");
  expect(existsSync(join(dir, "Justfile"))).toBe(true);
  expect(wt(main, "-D", "../app-ws/feat-a/").code).toBe(0);
  expect(existsSync(dir)).toBe(false);
  expect(sh(main, "git", "branch", "--list", "feat/a")).toBe("");
});

test("delete of a dirty worktree on y keeps an unmerged branch", () => {
  const dir = wt(main, "feat/a").out;
  sh(dir, "git", "commit", "-q", "--allow-empty", "-m", "wip");
  write(join(dir, ".gitignore"), "changed\n");
  const r = wtIn("y\n", main, "-d", "feat/a");
  expect(r.code).toBe(0);
  expect(r.err).toContain("   M .gitignore\n");
  expect(r.err).toContain("kept branch feat/a");
  expect(existsSync(dir)).toBe(false);
  expect(sh(main, "git", "worktree", "list", "--porcelain")).not.toContain(dir);
});

test("delete lists edited copies and keeps the worktree unless confirmed", () => {
  const dir = wt(main, "feat/a").out;
  write(join(dir, ".envrc"), "A=9\n");
  write(join(dir, "conf", "new.toml"), "n\n");
  const r = wtIn("\n", main, "-d", "feat/a");
  expect(r.code).toBe(1);
  expect(r.err).toContain("app-ws/feat-a has wt.copy files that differ from app (wt -u uploads)\n  .envrc\n  conf/new.toml (not in main)\n");
  expect(r.err).not.toContain("has changes");
  expect(r.err).toContain("drop 2 changes and delete the worktree? [y/N]");
  expect(r.err).toContain("aborted");
  expect(readFileSync(join(dir, ".envrc"), "utf8")).toBe("A=9\n");
  const yes = wtIn("y\n", main, "-d", "feat/a");
  expect(yes.code).toBe(0);
  expect(existsSync(dir)).toBe(false);
  expect(sh(main, "git", "branch", "--list", "feat/a")).toBe("");
});

test("delete by . from a subdirectory resolves the enclosing worktree", () => {
  const dir = wt(main, "feat/a").out;
  const r = wt(join(dir, "conf"), "-d", ".");
  expect(r.code).toBe(0);
  expect(r.out).toBe(main);
  expect(existsSync(dir)).toBe(false);
});

test("delete with a path outside any linked worktree fails", () => {
  wt(main, "feat/a");
  const r = wt(join(main, "conf"), "-d", ".");
  expect(r.code).toBe(1);
  expect(r.err).toContain("no linked worktree matches");
});

test("delete with an unknown target fails", () => {
  const r = wt(main, "-d", "nope");
  expect(r.code).toBe(1);
  expect(r.err).toContain("no linked worktree matches");
});

test("--linked lists linked worktrees for completion", () => {
  const dir = wt(main, "feat/a").out;
  expect(wt(main, "--linked").out).toBe(`feat/a\t${dir}`);
});

test("delete removes the parked folder in the background", async () => {
  const dir = wt(main, "feat/a").out;
  expect(wt(main, "-d", "feat/a").code).toBe(0);
  expect(existsSync(dir)).toBe(false);
  expect(sh(main, "git", "worktree", "list", "--porcelain")).not.toContain(dir);
  const trash = join(root, "app-ws", ".trash");
  for (let i = 0; i < 50 && readdirSync(trash).length > 0; i++) await Bun.sleep(20);
  expect(readdirSync(trash)).toEqual([]);
});

test("delete refuses a locked worktree and leaves it in place", () => {
  const dir = wt(main, "feat/a").out;
  sh(main, "git", "worktree", "lock", dir);
  for (const flag of ["-d", "-D"]) {
    const r = wt(main, flag, "feat/a");
    expect(r.code).toBe(1);
    expect(r.err).toContain("locked");
  }
  expect(existsSync(join(dir, ".envrc"))).toBe(true);
  expect(sh(main, "git", "worktree", "list", "--porcelain")).toContain(dir);
});

test("anchored literal patterns copy only the anchored paths", () => {
  sh(main, "git", "config", "--unset-all", "wt.copy");
  for (const p of ["/Justfile", "conf/local.toml"]) sh(main, "git", "config", "--add", "wt.copy", p);
  mkdirSync(join(main, "sub"));
  write(join(main, "sub", "Justfile"), "nested\n");
  const dir = wt(main, "feat/a").out;
  expect(existsSync(join(dir, "Justfile"))).toBe(true);
  expect(existsSync(join(dir, "conf", "local.toml"))).toBe(true);
  expect(existsSync(join(dir, "sub", "Justfile"))).toBe(false);
  expect(existsSync(join(dir, ".envrc"))).toBe(false);
  expect(wt(main, "-d", "feat/a").code).toBe(0);
});

test("wt.copy patterns are added once to the exclude file every worktree shares", () => {
  expect(sh(main, "git", "status", "--porcelain", "-uall")).toContain("Justfile");
  const dir = wt(main, "feat/a").out;
  expect(sh(main, "git", "status", "--porcelain", "-uall")).toBe("?? conf/other.txt");
  expect(sh(dir, "git", "status", "--porcelain", "-uall")).toBe("");
  sh(main, "git", "config", "--add", "wt.copy", "notes.md");
  wt(dir, "-s");
  const exclude = readFileSync(join(main, ".git", "info", "exclude"), "utf8");
  for (const p of [".envrc", "Justfile", "conf/*.toml", "notes.md"]) expect(exclude.split("\n").filter((l) => l === p)).toHaveLength(1);
  expect(readdirSync(join(main, ".git", "worktrees", "feat-a")).includes("info")).toBe(false);
});

/** Answers for the branches in the order of their paths, which is how wt asks. */
function fakeGh(nodes: (object | null)[]) {
  const r0 = Object.fromEntries(nodes.map((n, i) => [`b${i}`, { nodes: n ? [n] : [] }]));
  writeFileSync(join(root, "bin", "gh"), `#!/bin/sh\ncat <<'EOF'\n${JSON.stringify({ data: { r0 } })}\nEOF\n`);
  chmodSync(join(root, "bin", "gh"), 0o755);
  writeFileSync(join(root, "bin", "tmux"), "#!/bin/sh\nexit 1\n");
  chmodSync(join(root, "bin", "tmux"), 0o755);
}
const pr = (branch: string, state: string, headRefOid: string) => ({
  number: 7,
  state,
  isDraft: false,
  headRefName: branch,
  headRefOid,
  commits: { nodes: [] },
});

test("-m lists merged worktrees and -m -a deletes the safe ones with their branches", () => {
  for (const b of ["m1", "m2-dirty", "m3-ahead", "open"]) {
    expect(wt(main, b).code).toBe(0);
    sh(`${main}-ws/${b}`, "git", "commit", "-q", "--allow-empty", "-m", b);
  }
  const head = (b: string) => sh(main, "git", "rev-parse", b);
  const heads = ["m1", "m2-dirty", "m3-ahead", "open"].map(head);
  sh(`${main}-ws/m3-ahead`, "git", "commit", "-q", "--allow-empty", "-m", "later");
  write(`${main}-ws/m2-dirty/new`, "x");
  sh(main, "git", "config", "remote.origin.url", "git@github.com:o/r.git");
  fakeGh([pr("m1", "MERGED", heads[0]), pr("m2-dirty", "MERGED", heads[1]), pr("m3-ahead", "MERGED", heads[2]), pr("open", "OPEN", heads[3])]);

  const listed = wt(main, "-m");
  expect(listed.code).toBe(0);
  expect(listed.err).toMatch(/m1 +#7\n/);
  expect(listed.err).toMatch(/m2-dirty +#7 +kept: 1 change\n/);
  expect(listed.err).toMatch(/m3-ahead +#7 +kept: commits not in the pull request\n/);
  expect(listed.err).not.toContain("open");
  expect(existsSync(`${main}-ws/m1`)).toBe(true);

  expect(wtIn("n\n", main, "-m", "-a").code).toBe(1);
  expect(existsSync(`${main}-ws/m1`)).toBe(true);
  expect(wtIn("y\n", main, "-m", "-a").code).toBe(0);
  expect(readdirSync(`${main}-ws`).filter((d) => d !== ".trash").sort()).toEqual(["m2-dirty", "m3-ahead", "open"]);
  expect(sh(main, "git", "branch", "--list", "m1")).toBe("");
});
