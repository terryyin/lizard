// Whether the published GitHub Actions push trigger excludes one revision's
// whole change, read from Git alone: the workflow as published at the
// revision (ci-workflow-path-policy.mjs) and the name diff from its single
// parent. GitHub starts no run for a push carrying only such a change.
import {
  isPathIgnored,
  readCiPushPathsIgnore,
} from "./ci-workflow-path-policy.mjs";
import { git } from "./publication-git.mjs";

// Every changed path, deletions and both rename endpoints, NUL-separated.
const rangeDiff = ["diff", "--name-only", "--no-renames", "-z"];
export const exclusionDiffBasis = `git ${rangeDiff.join(" ")}`;

// The exclusion of `sha` from its parent under the workflow at
// `workflowPath`, or null for a merge or root revision, a workflow the narrow
// reader does not support or that ignores nothing, an empty change, or any
// changed path the push trigger does not exclude. Unreadable Git facts throw.
export async function publishedPushExclusion(inspection, sha, workflowPath) {
  const [, ...parents] = (
    await git(inspection, "rev-list", "--parents", "-n", "1", sha)
  ).stdout
    .trim()
    .split(" ");
  if (parents.length !== 1) return null;
  const [parent] = parents;
  const content = (await git(inspection, "show", `${sha}:${workflowPath}`))
    .stdout;
  const pathsIgnore = readCiPushPathsIgnore(content);
  if (!pathsIgnore?.length) return null;
  const paths = (await git(inspection, ...rangeDiff, parent, sha, "--")).stdout
    .split("\0")
    .filter(Boolean);
  if (!paths.length || !paths.every((path) => isPathIgnored(path, pathsIgnore)))
    return null;
  return { parent, pathsIgnore, paths };
}
