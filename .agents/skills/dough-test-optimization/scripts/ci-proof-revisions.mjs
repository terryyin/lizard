// What local Git says for a lead reading (./ci-proof-leads.mjs): the
// checkout's root, the requested revision, how an attempt's revision relates
// to it, the commits and in-scope paths between them, and the project's
// repository and default branch as its `origin` remote names them.
import { git } from "../../dough-execute-plan/scripts/publication-git.mjs";

const output = async (root, ...args) =>
  (await git(root, ...args)).stdout.trim();

export const checkoutRoot = (directory) =>
  output(directory, "rev-parse", "--show-toplevel");

export async function resolvedRevision(root, spec) {
  const revision = await output(
    root,
    "rev-parse",
    "--verify",
    "--quiet",
    "--end-of-options",
    `${spec}^{commit}`,
  ).catch(() => "");
  if (!/^[0-9a-f]{40}$/.test(revision))
    throw new Error(`Git cannot name a commit for revision ${spec}`);
  return revision;
}

// "requested", "ancestor", "other", or "unknown" when local Git lacks it;
// each revision is asked of Git once.
export function ancestryOf(root, requested) {
  const known = new Map();
  const judged = async (revision) => {
    if (revision === requested) return "requested";
    try {
      await git(root, "merge-base", "--is-ancestor", revision, requested);
      return "ancestor";
    } catch (error) {
      return error.code === 1 ? "other" : "unknown";
    }
  };
  return (revision) => {
    if (!known.has(revision)) known.set(revision, judged(revision));
    return known.get(revision);
  };
}

export async function commitsBetween(root, ancestor, requested) {
  return Number(
    await output(root, "rev-list", "--count", `${ancestor}..${requested}`),
  );
}

// Renames count as a deletion and an addition.
export async function changedPaths(root, from, to, paths) {
  const { stdout } = await git(
    root,
    "diff",
    "--name-status",
    "--no-renames",
    "-z",
    from,
    to,
    "--",
    ...paths,
  );
  const fields = stdout.split("\0").filter((field) => field !== "");
  const changed = [];
  for (let index = 0; index + 1 < fields.length; index += 2)
    changed.push({ status: fields[index], path: fields[index + 1] });
  return changed;
}

export async function originRepository(root) {
  const url = await output(root, "remote", "get-url", "origin").catch(() => "");
  const hosted =
    /^(?:[a-z][a-z0-9+.-]*:\/\/[^/]+\/|[^/@:\s]+@[^/:\s]+:)(.+?)(?:\.git)?\/?$/i.exec(
      url,
    );
  const parts = hosted?.[1].split("/") ?? [];
  return parts.length >= 2 ? parts.slice(-2).join("/") : undefined;
}

export async function defaultBranch(root) {
  const remote = await output(
    root,
    "symbolic-ref",
    "--quiet",
    "--short",
    "refs/remotes/origin/HEAD",
  ).catch(() => "");
  if (remote.startsWith("origin/")) return remote.slice("origin/".length);
  const current = await output(root, "branch", "--show-current").catch(
    () => "",
  );
  return current || undefined;
}
