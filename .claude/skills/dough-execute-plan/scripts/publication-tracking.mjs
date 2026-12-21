// What a clone knows of a remote branch: its tracking ref, fetched or recorded
// for the exact branch a command reconciles. A clone may track fewer branches
// than that, as a cloud host's does.
import { configuredValues, git } from "./publication-git-process.mjs";

// Branch name from an authorized heads ref (refs/heads/NAME → NAME).
export function targetBranchName(targetRef) {
  if (!targetRef.startsWith("refs/heads/")) {
    throw new Error(`authorized target must be a branch ref: ${targetRef}`);
  }
  return targetRef.slice("refs/heads/".length);
}

// Authorized publication target as the workspace's remote-tracking ref.
export function originTrackingRef(targetRef, remote = "origin") {
  return `${remote}/${targetBranchName(targetRef)}`;
}

// The fetch refspecs `cwd` configures for `remote`.
const fetchRefspecs = (cwd, remote) =>
  configuredValues(cwd, `remote.${remote}.fetch`);

// Whether `refspecs` keep the tracking ref of `branch` current.
function tracksBranch(refspecs, branch) {
  const ref = `refs/heads/${branch}`;
  return refspecs.some((refspec) => {
    const [source] = refspec.replace(/^\+/, "").split(":");
    return source.endsWith("*")
      ? ref.startsWith(source.slice(0, -1))
      : source === ref;
  });
}

// Record an accepted push of `sha` as Git itself does only for a branch the
// clone tracks, so later work in a narrower clone still finds it published.
export async function recordAcceptedPush(cwd, sha, remote, targetRef) {
  const refspecs = await fetchRefspecs(cwd, remote);
  const branch = targetBranchName(targetRef);
  if (refspecs.length === 0 || tracksBranch(refspecs, branch)) return;
  const tracking = `refs/remotes/${originTrackingRef(targetRef, remote)}`;
  await git(cwd, "update-ref", tracking, sha);
}

// Read the authorized remote-tracking tip, or null when it is absent.
export async function fetchedTarget(workspace, targetRef, remote = "origin") {
  return readTrackingTip(workspace, originTrackingRef(targetRef, remote));
}

// Fetch `branch` of `remote` into its tracking ref, also in a clone whose own
// fetch configuration does not track that branch.
export async function fetchBranch(cwd, remote, branch) {
  const refspec = `+refs/heads/${branch}:refs/remotes/${remote}/${branch}`;
  await git(cwd, "fetch", "--quiet", remote, refspec);
}

// Fetch `remote` as the clone configures it, and `branch` even in a clone that
// does not track it. A branch the remote does not have stays unfetched.
export async function fetchRemoteWith(cwd, remote, branch) {
  await git(cwd, "fetch", remote);
  if (tracksBranch(await fetchRefspecs(cwd, remote), branch)) return;
  try {
    await fetchBranch(cwd, remote, branch);
  } catch (error) {
    if (!/couldn't find remote ref/.test(error.stderr ?? "")) throw error;
  }
}

// Fetch and pin the observed tip of an authorized tracking ref for a decision.
export async function observePublicationTarget(workspace, remote, tracking) {
  await fetchRemoteWith(workspace, remote, tracking.slice(remote.length + 1));
  return readTrackingTip(workspace, tracking);
}

export async function readTrackingTip(workspace, tracking) {
  try {
    return (await git(workspace, "rev-parse", tracking)).stdout.trim();
  } catch (error) {
    const text = `${error.stderr ?? ""}\n${error.message ?? ""}`;
    if (
      error.code === 128 ||
      /unknown revision|Needed a single revision|ambiguous argument/.test(text)
    ) {
      return null;
    }
    throw error;
  }
}
