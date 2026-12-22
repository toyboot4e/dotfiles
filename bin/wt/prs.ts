// The latest pull request of each branch, asked from GitHub in one request for all the repositories.

import { $ } from "bun";

export type Pr = {
  branch: string;
  number: number;
  state: "OPEN" | "CLOSED" | "MERGED";
  draft: boolean;
  /** The head commit on GitHub */
  head: string;
  ci?: "pass" | "fail" | "pending";
};

const CI: Record<string, Pr["ci"]> = {
  SUCCESS: "pass",
  FAILURE: "fail",
  ERROR: "fail",
  PENDING: "pending",
  EXPECTED: "pending",
};

const FIELDS = `number state isDraft headRefName headRefOid
  commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }`;

type Node = {
  number: number;
  state: Pr["state"];
  isDraft: boolean;
  headRefName: string;
  headRefOid: string;
  commits: { nodes: { commit: { statusCheckRollup: { state: string } | null } }[] };
};

/** Keyed by branch, for each repository in turn. Repositories that are not on GitHub have none. */
export async function fetchPrs(repos: { path: string; branches: string[] }[]): Promise<Map<string, Pr>[]> {
  const slugs = await Promise.all(
    repos.map(async ({ path }) => {
      const url = (await $`git -C ${path} config --get remote.origin.url`.quiet().nothrow()).stdout.toString();
      return /github\.com[:/]([^/\s]+)\/([^/\s]+?)(?:\.git)?\s*$/.exec(url)?.slice(1);
    }),
  );
  const parts = repos.flatMap(({ branches }, i) => {
    const slug = slugs[i];
    if (!slug || branches.length === 0) return [];
    const each = branches.map(
      (b, j) =>
        `b${j}: pullRequests(headRefName: ${JSON.stringify(b)}, first: 1,
          orderBy: { field: CREATED_AT, direction: DESC }) { nodes { ${FIELDS} } }`,
    );
    return `r${i}: repository(owner: ${JSON.stringify(slug[0])}, name: ${JSON.stringify(slug[1])}) { ${each.join("\n")} }`;
  });
  if (parts.length === 0) return repos.map(() => new Map());
  const r = await $`gh api graphql -f ${`query=query { ${parts.join("\n")} }`}`.quiet().nothrow();
  // One repository out of reach fails the command, but the others are answered
  let data: Record<string, Record<string, { nodes: Node[] }> | null> | undefined;
  try {
    data = JSON.parse(r.stdout.toString()).data;
  } catch {}
  if (!data) throw new Error(`cannot ask GitHub: ${r.stderr.toString().trim() || "no answer"}`);
  return repos.map((_, i) => {
    const nodes = Object.values(data[`r${i}`] ?? {}).flatMap((b) => b.nodes);
    return new Map(
      nodes.map((n) => [
        n.headRefName,
        {
          branch: n.headRefName,
          number: n.number,
          state: n.state,
          draft: n.isDraft,
          head: n.headRefOid,
          ci: CI[n.commits.nodes[0]?.commit.statusCheckRollup?.state ?? ""],
        },
      ]),
    );
  });
}
