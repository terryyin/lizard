// Inherited evidence for a registered revision the published push trigger
// excluded from CI: no run exists at the revision, so the current attempt at
// the nearest first-parent ancestor that actually ran stands behind it,
// recorded beside the revision's own exact state and never as its result.
//
// Exclusion is proved from Git and the provider's listing together: a listed
// same-target push run at the ancestor proves it was a pushed tip, and every
// single-parent edge from it to the revision changed only paths the unchanged
// published policy ignores (ci-published-exclusion.mjs), so no grouping of
// those commits into pushes could have started a run. A merge, a covered or
// workflow change at any edge, an exact attempt at the revision, or any
// unreadable fact proves nothing and leaves the revision on its exact path.
// Every poll observes afresh; only immutable Git edge facts are kept.
import { isDeepStrictEqual } from "node:util";
import { attemptState, preferredAttempt } from "./ci-attempt-state.mjs";
import { GitHubAcquisitionHeld } from "./ci-github-actions.mjs";
import { currentAttemptIdentityMismatch } from "./ci-integrated-state-policy.mjs";
import {
  exclusionDiffBasis,
  publishedPushExclusion,
} from "./ci-published-exclusion.mjs";

// Edges followed behind one revision, and paths recorded per edge.
const edgeBound = 50;
const recordedPathBound = 20;
const edgeCacheBound = 500;

// A revision's edge never changes, so a readable answer is kept for later
// polls. An unreadable one throws and is asked again.
const edges = new Map();
async function excludedEdge(repoDir, sha, workflowPath) {
  const key = [repoDir, workflowPath, sha].join("\0");
  if (!edges.has(key)) {
    const edge = await publishedPushExclusion(repoDir, sha, workflowPath);
    if (edges.size >= edgeCacheBound) edges.clear();
    edges.set(key, edge);
  }
  return edges.get(key);
}

// A failed read of a proven source attempt. It decides nothing about the
// revision: the poll that met it owns the failure, and `cause` is the read's
// own error.
export class InheritedSourceReadFailed extends Error {
  constructor(cause) {
    super(`Inherited CI source read failed: ${cause?.message ?? cause}`, {
      cause,
    });
  }
}

// The proven interval behind `requested`: its excluded edges, newest first,
// and the listed attempts at the pushed basis they lead to. Undefined when
// exclusion is not proved.
async function provenInterval(requested, workflowPath, { repoDir, listed }) {
  const tip = await excludedEdge(repoDir, requested, workflowPath);
  if (!tip) return;
  const bySha = Map.groupBy(await listed(), (run) =>
    run.headSha?.toLowerCase(),
  );
  const proven = [];
  let sha = requested;
  while (!bySha.has(sha)) {
    if (proven.length >= edgeBound) return;
    const edge = await excludedEdge(repoDir, sha, workflowPath);
    if (
      !edge ||
      edge.paths.includes(workflowPath) ||
      !isDeepStrictEqual(edge.pathsIgnore, tip.pathsIgnore)
    )
      return;
    proven.push({
      sha,
      parent: edge.parent,
      paths: edge.paths.slice(0, recordedPathBound),
      pathCount: edge.paths.length,
    });
    sha = edge.parent.toLowerCase();
  }
  // An exact attempt at the requested revision keeps its own authority.
  if (!proven.length) return;
  return {
    sourceSha: sha,
    attempts: bySha.get(sha),
    exclusion: {
      workflow: workflowPath,
      pathsIgnore: tip.pathsIgnore,
      basis: exclusionDiffBasis,
      edges: proven,
    },
  };
}

// One poll's observer: the `inherited` evidence for an undiscovered
// `revision`, or undefined. `policy` names the selected check, its push
// context and, for an adapter's declaration, its published workflow; an
// acquisition without one (an undeclared adapter) inherits nothing. A GitHub
// run matches by its event; an adapter attempt only when the adapter names
// the target branch, the check and the context.
// `listCandidates()` lists this poll's runs and bounded target history;
// `readCurrentAttempt(run)` reads a listed run's authoritative current
// attempt, once per poll for every revision sharing that source. A read that
// fails rejects with InheritedSourceReadFailed.
export function excludedRevisionObserver(
  policy,
  { branch, repoDir, listCandidates, readCurrentAttempt, signal },
) {
  const stopped = (error) =>
    error instanceof GitHubAcquisitionHeld || signal?.aborted;
  const workflowPath =
    policy?.workflow ??
    (policy && !/^\d+$/.test(policy.check)
      ? `.github/workflows/${policy.check}`
      : undefined);
  const reads = new Map();
  const currentAttempt = (run) => {
    const key = String(run.databaseId);
    if (!reads.has(key))
      reads.set(
        key,
        Promise.resolve()
          .then(() => readCurrentAttempt(run))
          .catch((error) => {
            throw stopped(error) ? error : new InheritedSourceReadFailed(error);
          }),
      );
    return reads.get(key);
  };
  const listed = async () =>
    (await listCandidates()).filter((run) =>
      run.event === undefined
        ? run.providerBranch === branch &&
          run.check === policy.check &&
          run.context === policy.context
        : run.event === policy.context && run.headBranch === branch,
    );

  return async (revision, observedAt) => {
    if (!workflowPath || !repoDir || !readCurrentAttempt) return;
    if (revision.state !== "undiscovered") return;
    let interval;
    try {
      interval = await provenInterval(revision.sha, workflowPath, {
        repoDir,
        listed,
      });
    } catch (error) {
      if (stopped(error)) throw error;
      // Unreadable history, policy or listing proves no exclusion.
      return;
    }
    if (!interval) return;
    const { sourceSha, attempts, exclusion } = interval;
    // The read's failure is the poll's (see InheritedSourceReadFailed); only a
    // source that answers as something else is a gap.
    const run = preferredAttempt(attempts);
    const current = await currentAttempt(run);
    // A rerun replaces the listed attempt: the current one is the source.
    const mismatch = currentAttemptIdentityMismatch(
      { ...run, attempt: current.attempt },
      sourceSha,
      current,
      { branch, policy },
    );
    if (mismatch)
      return {
        exclusion,
        source: {
          sha: sourceSha,
          branch,
          check: policy.check,
          event: policy.context,
        },
        gap: {
          reason: "source_unavailable",
          detail: String(mismatch).slice(0, 300),
        },
      };
    const outcome = attemptState(current);
    return {
      exclusion,
      source: {
        sha: sourceSha,
        branch: current.headBranch,
        check: current.check,
        event: current.context,
        runId: current.databaseId,
        attempt: current.attempt,
        url: current.url,
        outcome,
        ...(outcome === "pending" ? { observedAt } : {}),
      },
    };
  };
}
