// The mailbox's per-revision coverage records: one JSON file per registered
// revision, written by observation (ci-mailbox-revision-coverage.mjs) and read
// by completion and shutdown.
import { existsSync, mkdirSync, readFileSync, readdirSync } from "node:fs";
import { join } from "node:path";
import { isFullGitRevision } from "./ci-revisions.mjs";
import { publishJson } from "./ci-mailbox-json-file.mjs";

const revisionDirectory = (directory) => join(directory, "coverage");

function revisionPath(directory, sha) {
  if (!isFullGitRevision(sha))
    throw new Error("Expected a full Git revision SHA");
  return join(revisionDirectory(directory), `${sha.toLowerCase()}.json`);
}

export function registerPushedRevision(
  directory,
  sha,
  { onlyIfMissing = false } = {},
) {
  const path = revisionPath(directory, sha);
  const normalized = sha.toLowerCase();
  if (onlyIfMissing && listRegisteredRevisions(directory).includes(normalized))
    return;
  mkdirSync(revisionDirectory(directory), { recursive: true, mode: 0o700 });
  if (!existsSync(path))
    publishJson(revisionDirectory(directory), `${normalized}.json`, {
      sha: normalized,
      state: "undiscovered",
    });
  return readRevisionCoverage(directory).find(
    (revision) => revision.sha === normalized,
  );
}

function revisionRecordNames(directory) {
  const coverage = revisionDirectory(directory);
  if (!existsSync(coverage)) return [];
  return readdirSync(coverage)
    .filter(
      (name) =>
        name.toLowerCase().endsWith(".json") &&
        isFullGitRevision(name.slice(0, -5)),
    )
    .sort();
}

// Registered SHAs from record names alone, cheap enough to check often.
export function listRegisteredRevisions(directory) {
  return revisionRecordNames(directory).map((name) => name.slice(0, -5));
}

export function readRevisionCoverage(directory) {
  const coverage = revisionDirectory(directory);
  return revisionRecordNames(directory).map((name) =>
    missingExactRun(JSON.parse(readFileSync(join(coverage, name), "utf8"))),
  );
}

// An earlier observer recorded an ignored-only revision as `not_required` with
// an ancestor `basis`. No exact run exists for it, so read it as undiscovered:
// its basis establishes no success, failure or pending progress.
function missingExactRun(record) {
  if (record.state !== "not_required") return record;
  const revision = { ...record, state: "undiscovered" };
  delete revision.basis;
  return revision;
}

// The verdicts a recorded state may prove.
export const revisionVerdicts = new Set(["success", "failure"]);

export const pendingFreshnessMs = 2 * 60 * 1000;

// A read-only explanation of current progress, never a completion verdict.
// Observation stamps these times locally; provider times do not renew them.
export function freshPendingRevision(revision, now = Date.now()) {
  if (!revision || revisionVerdicts.has(revision.state)) return;
  const fresh = (observedAt) =>
    Number.isFinite(observedAt) &&
    now >= observedAt &&
    now - observedAt <= pendingFreshnessMs;
  if (revision.state === "pending" && fresh(revision.observedAt))
    return {
      source: "attempt",
      sha: revision.sha,
      observedAt: revision.observedAt,
      ...(revision.checkedBy ? { checkedBy: revision.checkedBy } : {}),
    };
  if (revision.queue && fresh(revision.queue.observedAt))
    return { source: "queue", ...revision.queue };
  const progress = revision.integrated?.progress;
  if (progress && fresh(progress.observedAt))
    return {
      source: "attempt",
      ...progress,
      checkedBy: { runId: progress.runId, attemptId: progress.attempt },
    };
}

// Replaces `record`, keyed by its own normalized SHA.
export function publishRevisionRecord(directory, record) {
  publishJson(revisionDirectory(directory), `${record.sha}.json`, record);
}
