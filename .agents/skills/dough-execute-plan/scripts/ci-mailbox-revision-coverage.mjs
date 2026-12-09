import { existsSync } from "node:fs";
import { join } from "node:path";
import { publishJson } from "./ci-mailbox-json-file.mjs";
import {
  candidateLookupUnavailable,
  integratedStateJudge,
} from "./ci-integrated-state.mjs";
import { queueProgressReader } from "./ci-mailbox-queue-progress.mjs";
import {
  freshPendingRevision,
  publishRevisionRecord,
  readRevisionCoverage,
} from "./ci-mailbox-revision-records.mjs";

// States that, once recorded, are not reclassified on a later poll unless an
// exact attempt for that revision's own SHA appears (checked first, always).
// A revision without an exact attempt stays undiscovered: no other revision's
// run supplies its state.
const terminalRevisionStates = ["success", "failure", "incomplete"];

// The preferred attempt among one revision's exact matches: a current
// success, then one still running, then the newest listed.
function preferredAttempt(attempts) {
  return (
    attempts.find(
      ({ status, conclusion }) =>
        status === "completed" && conclusion === "success",
    ) ??
    attempts.find(({ status }) => status !== "completed") ??
    attempts[0]
  );
}

function attemptState(attempt) {
  if (attempt.status !== "completed") return "pending";
  if (attempt.conclusion === "success") return "success";
  if (attempt.conclusion === "cancelled") return "incomplete";
  return "failure";
}

function observedRevision(revision, attempt) {
  return {
    sha: revision.sha,
    state: attemptState(attempt),
    checkedBy: { runId: attempt.databaseId, attemptId: attempt.attempt },
    registeredAt: revision.registeredAt,
  };
}

export const discoveryDelayBoundMs = 10 * 60 * 1000;
export const discoveryAdvisoryMarkerName = "discovery-advisory.json";

function discoveryAdvisoryMarkerPath(directory) {
  return join(directory, discoveryAdvisoryMarkerName);
}

export function discoveryAdvisoryEmitted(directory) {
  return existsSync(discoveryAdvisoryMarkerPath(directory));
}

// Under a declared `integratedPolicy`, each eligible revision also records
// `integrated`: its descendant-candidate judgement (ci-integrated-state.mjs)
// from this poll's runs plus `discoverIntegratedCandidates`' bounded history,
// with `readCurrentAttempt` under the observation's `signal`. It is replaced
// every poll, never retained.
export async function observeRevisionCoverage(
  directory,
  runs,
  request,
  observedAt = Date.now(),
  {
    repoDir = request.root,
    discoverIntegratedCandidates,
    discoverQueue,
    readCurrentAttempt,
    integratedPolicy,
    signal,
  } = {},
) {
  const events = [];
  const queue = (await discoverQueue?.()) ?? [];
  const queueProgress = queueProgressReader(queue, {
    branch: request.branch,
    integratedPolicy,
    repoDir,
    observedAt,
  });
  // One bounded history listing per poll, shared by every judged revision.
  let historyRuns;
  const judgeIntegratedState = integratedStateJudge(integratedPolicy, {
    repo: request.repo,
    remote: request.remote,
    branch: request.branch,
    repoDir,
    listCandidates: async () => {
      historyRuns ??= (await discoverIntegratedCandidates?.()) ?? [];
      return [...runs, ...historyRuns];
    },
    readCurrentAttempt,
    signal,
  });

  for (const revision of readRevisionCoverage(directory)) {
    const matches = runs.filter(
      ({ headSha }) => headSha?.toLowerCase() === revision.sha,
    );
    const registeredAt = revision.registeredAt ?? observedAt;
    let next;
    const attempt = preferredAttempt(matches);
    if (attempt) {
      next = observedRevision({ ...revision, registeredAt }, attempt);
    } else if (terminalRevisionStates.includes(revision.state)) {
      next = revision;
    } else {
      next = { sha: revision.sha, state: "undiscovered", registeredAt };
    }
    next = await judgeIntegratedState(next);
    if (next.integrated?.progress)
      next.integrated.progress.observedAt = observedAt;
    // Every successful poll replaces progress, including unsupported/empty
    // queue snapshots, and renews only actual attempts observed this poll.
    delete next.queue;
    delete next.observedAt;
    if (next.state === "pending") next.observedAt = observedAt;
    const progress = await queueProgress(next);
    if (progress) next.queue = progress;
    publishRevisionRecord(directory, next);
  }

  if (!discoveryAdvisoryEmitted(directory)) {
    const undiscovered = readRevisionCoverage(directory).filter(
      (revision) =>
        revision.state === "undiscovered" &&
        !freshPendingRevision(revision, observedAt),
    );
    const overdue = undiscovered.some(
      ({ registeredAt }) =>
        registeredAt !== undefined &&
        observedAt - registeredAt > discoveryDelayBoundMs,
    );
    if (overdue) {
      events.push({
        type: "CI_DISCOVERY_DELAYED",
        repo: request.repo,
        branch: request.branch,
        revisions: undiscovered.map(({ sha }) => sha).sort(),
      });
      publishJson(directory, discoveryAdvisoryMarkerName, { emitted: true });
    }
  }
  return events;
}

// A failed discovery withdraws pending progress and integrated-state evidence.
// Actual attempt states remain recorded, but cannot explain fresh progress
// until a later successful poll observes them again.
export function withdrawIntegratedState(directory, error) {
  for (const revision of readRevisionCoverage(directory)) {
    const next = { ...revision };
    delete next.queue;
    delete next.observedAt;
    if (revision.integrated)
      next.integrated = candidateLookupUnavailable(
        revision.integrated.policy,
        error,
      );
    publishRevisionRecord(directory, next);
  }
}
