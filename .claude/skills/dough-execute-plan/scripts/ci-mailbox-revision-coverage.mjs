import { existsSync } from "node:fs";
import { join } from "node:path";
import { attemptState, preferredAttempt } from "./ci-attempt-state.mjs";
import {
  excludedRevisionObserver,
  InheritedSourceReadFailed,
} from "./ci-excluded-revision.mjs";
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
// every poll, never retained. So is `inherited`, the source attempt behind a
// revision the acquisition's `pushExclusionPolicy` proves excluded from CI
// (ci-excluded-revision.mjs), read from the same listing. A failed read of
// that source leaves the revisions behind it without inherited evidence and,
// once every record of the poll is published, rejects with the failure.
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
    pushExclusionPolicy,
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
  const poll = {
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
  };
  const judgeIntegratedState = integratedStateJudge(integratedPolicy, poll);
  const observeExcluded = excludedRevisionObserver(pushExclusionPolicy, poll);
  let sourceReadFailure;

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
    delete next.inherited;
    const inherited = await observeExcluded(next, observedAt).catch((error) => {
      if (!(error instanceof InheritedSourceReadFailed)) throw error;
      sourceReadFailure = error;
    });
    if (inherited) next.inherited = inherited;
    // Every successful poll replaces progress, including unsupported/empty
    // queue snapshots, and renews only actual attempts observed this poll.
    delete next.queue;
    delete next.observedAt;
    if (next.state === "pending") next.observedAt = observedAt;
    const progress = await queueProgress(next);
    if (progress) next.queue = progress;
    publishRevisionRecord(directory, next);
  }

  // Before any missing-build advisory: an unread source explains nothing yet.
  if (sourceReadFailure) throw sourceReadFailure;
  if (!discoveryAdvisoryEmitted(directory)) {
    const undiscovered = readRevisionCoverage(directory).filter(
      (revision) =>
        revision.state === "undiscovered" &&
        // An established skip explains its missing run.
        !revision.inherited &&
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

// A failed discovery withdraws pending progress, integrated-state evidence
// and inherited evidence.
// Actual attempt states remain recorded, but cannot explain fresh progress
// until a later successful poll observes them again.
export function withdrawPollEvidence(directory, error) {
  for (const revision of readRevisionCoverage(directory)) {
    const next = { ...revision };
    delete next.queue;
    delete next.observedAt;
    delete next.inherited;
    if (revision.integrated)
      next.integrated = candidateLookupUnavailable(
        revision.integrated.policy,
        error,
      );
    publishRevisionRecord(directory, next);
  }
}
