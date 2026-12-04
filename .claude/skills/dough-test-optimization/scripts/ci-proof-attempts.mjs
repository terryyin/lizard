// The attempt whose retained CI proof a lead reading uses: the newest
// successful attempt at the requested revision, else at an ancestor by local
// Git, else the newest completed one that did not succeed, likewise.
import { discoverCommandAttempts } from "../../dough-execute-plan/scripts/ci-command-adapter.mjs";
import { createGitHubActions } from "../../dough-execute-plan/scripts/ci-github-actions.mjs";
import {
  readCiAdapterSummary,
  readGitHubActionsSummary,
} from "./ci-proof-read.mjs";

// GitHub's largest page.
const LISTED_ATTEMPTS = 100;

// CI's newest attempts, newest first, from the GitHub Actions workflow or
// the CI adapter's discover on every branch.
export async function listedAttempts(ci, signal) {
  if (ci.adapter === undefined) {
    const runs = await createGitHubActions({
      repo: ci.repository,
      gh: ci.gitHub.readGitHubActions,
      workflow: ci.workflow,
    }).listRuns({ limit: LISTED_ATTEMPTS }, signal);
    return runs.map((run) => ({
      runId: run.databaseId,
      runAttempt: run.attempt,
      revision: String(run.headSha).toLowerCase(),
      status: run.status,
      conclusion: run.conclusion ?? null,
    }));
  }
  const { attempts } = await discoverCommandAttempts(
    {
      command: ci.adapter,
      repo: ci.repository,
      branch: ci.branch,
      root: ci.root,
      includeOtherBranches: true,
    },
    signal,
  );
  return attempts.map((run) => ({
    runId: String(run.databaseId),
    attemptId: String(run.attempt),
    branch: ci.branch,
    revision: run.headSha.toLowerCase(),
    status: run.status,
    conclusion: run.conclusion ?? null,
  }));
}

const isCompleted = (attempt) => attempt.status === "completed";
const succeeded = (attempt) =>
  isCompleted(attempt) && attempt.conclusion === "success";
const failedOrIncomplete = (attempt) =>
  isCompleted(attempt) && !succeeded(attempt);

export async function chosenAttempt(attempts, requested, ancestry) {
  const newestOf = async (candidates) => {
    const exact = candidates.find((attempt) => attempt.revision === requested);
    if (exact) return exact;
    for (const attempt of candidates)
      if ((await ancestry(attempt.revision)) === "ancestor") return attempt;
    return undefined;
  };
  return (
    (await newestOf(attempts.filter(succeeded))) ??
    (await newestOf(attempts.filter(failedOrIncomplete)))
  );
}

export const identityOf = (attempt) =>
  attempt.attemptId === undefined
    ? `run ${attempt.runId} attempt ${attempt.runAttempt}`
    : `attemptId ${attempt.attemptId}${attempt.runId === attempt.attemptId ? "" : ` (run ${attempt.runId})`}`;

// ATTEMPT as a read asks for it, which a summary must name to be ATTEMPT's.
export const askedOf = (repository, attempt) =>
  attempt.attemptId === undefined
    ? {
        repository,
        runId: Number(attempt.runId),
        runAttempt: Number(attempt.runAttempt),
        revision: attempt.revision,
      }
    : { repository, attemptId: attempt.attemptId, revision: attempt.revision };

export function readAttemptSummary(ci, attempt, signal) {
  if (ci.adapter === undefined)
    return readGitHubActionsSummary(
      ci.repository,
      askedOf(ci.repository, attempt),
      signal,
      ci.gitHub,
    );
  return readCiAdapterSummary(ci.adapter, ci.repository, attempt, {
    signal,
    cwd: ci.root,
  });
}

export const ciName = (ci) =>
  ci.adapter === undefined
    ? `GitHub Actions workflow ${ci.workflow}`
    : "the CI adapter";

export const ciSource = (ci) =>
  ci.adapter === undefined
    ? ciName(ci)
    : `${ciName(ci)} (${ci.adapter.join(" ")})`;
