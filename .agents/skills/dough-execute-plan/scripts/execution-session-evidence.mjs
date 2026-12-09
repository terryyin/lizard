// A workflow session's local evidence: one per-worktree file at the Git
// path `open-dough/session-record` holding the session UUID, workflow, story
// and the ordered accepted increment pairs. A fresh native claim, admission or
// preparation announcement starts a new UUID; a resumed start keeps the file.
import { randomUUID } from "node:crypto";
import {
  readGitPathJson,
  withGitPathJsonLock,
} from "./git-path-json-store.mjs";
import { executionSessionWorkflow } from "./session-record.mjs";

const sessionEvidencePath = "open-dough/session-record";

export function readSessionEvidence(workspace) {
  return readGitPathJson(workspace, sessionEvidencePath);
}

function writeSessionEvidence(workspace, evidence) {
  return withGitPathJsonLock(workspace, sessionEvidencePath, ({ write }) =>
    write(evidence),
  );
}

function updateSessionEvidence(workspace, update) {
  return withGitPathJsonLock(
    workspace,
    sessionEvidencePath,
    ({ read, write }) => {
      const kept = read();
      const next = update(kept);
      return next === kept ? kept : write(next);
    },
  );
}

function freshSession(sessionId, story, workflow = executionSessionWorkflow) {
  return {
    sessionId,
    workflow,
    ...(story ? { story } : {}),
    ranges: [],
  };
}

// A fresh native claim, admission or preparation announcement: a new UUID
// with no ranges yet, under the starting workflow.
export function beginNativeSession(workspace, { story, workflow } = {}) {
  return writeSessionEvidence(
    workspace,
    freshSession(randomUUID(), story, workflow),
  );
}

// Adopt already verified ranges from a borrowed native checkout.
export function retainAdmittedSession(workspace, { sessionId, story, ranges }) {
  return writeSessionEvidence(workspace, {
    ...freshSession(sessionId, story),
    ranges,
  });
}

/**
 * Appends one accepted increment's exact pair. `reference` is the Dashboard
 * launch's landing-context reference when this publication carried one.
 * @param {string} workspace
 * @param {{ base: string, candidate: string, reference?: string, story?: string, uncertainty?: string }} accepted
 */
export function recordAcceptedIncrement(workspace, accepted) {
  return updateSessionEvidence(workspace, (kept) =>
    acceptedIncrement(kept, accepted),
  );
}

function acceptedIncrement(
  kept,
  { base, candidate, reference, story, uncertainty },
) {
  const range = { base, candidate, ...(uncertainty && { uncertainty }) };
  const evidence =
    reference && kept?.sessionId !== reference
      ? freshSession(reference, story ?? kept?.story)
      : (kept ?? freshSession(randomUUID()));
  if (sameAcceptedPair(evidence.ranges.at(-1), range)) return evidence;
  return { ...evidence, ranges: [...evidence.ranges, range] };
}

function sameAcceptedPair(prior, range) {
  return prior?.base === range.base && prior?.candidate === range.candidate;
}

// Closes the native session `sessionId` at the close time its sealed record
// carries, so a later close in this workspace cannot reuse its identity.
export function closeNativeSession(workspace, { sessionId, closedAt }) {
  return updateSessionEvidence(workspace, (kept) => {
    if (kept?.sessionId !== sessionId || kept.closedAt) return kept;
    return { ...kept, closedAt };
  });
}

// A Story Branch session's branch publications carry no landing context, so
// its evidence starts native; the integration's launch reference then names
// the same session, keeping its recorded ranges and story. A closed session
// keeps its sealed identity.
export function adoptLaunchReference(workspace, reference) {
  return updateSessionEvidence(workspace, (kept) => {
    if (!kept || kept.closedAt || kept.sessionId === reference) return kept;
    return { ...kept, sessionId: reference };
  });
}

/**
 * Seals the session at its close: appends the accepted closure pair unless
 * delivery already recorded it, keeps `closing` (what the close already
 * settled, such as its completion receipt), and fixes the close time before
 * the first record publication attempt, so a rerun keeps the original close
 * time and ranges and resumes after what `closing` holds.
 * @param {string} workspace
 * @param {{ base: string, candidate: string }} closure
 * @param {object} closing
 * @param {() => Date} now
 */
export function sealSessionEvidence(
  workspace,
  closure,
  closing,
  now = () => new Date(),
) {
  return updateSessionEvidence(workspace, (kept) => {
    if (kept?.closedAt) return kept;
    const held = kept?.ranges.some(
      (range) => range.candidate === closure.candidate,
    );
    const evidence = held ? kept : acceptedIncrement(kept, closure);
    return { ...evidence, closing, closedAt: now().toISOString() };
  });
}
