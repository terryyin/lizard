import { createGitHubFailureAcquisition } from "./ci-failures.mjs";
import { createGitHubActions } from "./ci-github-actions.mjs";

// An explicitly supplied display name only confirms the workflow the selector
// chose: a selected run reporting another name is inconsistent setup,
// rejected loudly instead of silently dropped.
const expectedWorkflowName = process.env.DOUGH_CI_WORKFLOW_NAME || undefined;

function assertExpectedWorkflowName(runs, workflow) {
  const misnamed = expectedWorkflowName
    ? runs.find(({ workflowName }) => workflowName !== expectedWorkflowName)
    : undefined;
  if (misnamed)
    throw new Error(
      `DOUGH_CI_WORKFLOW_NAME ${JSON.stringify(expectedWorkflowName)} does not match ${JSON.stringify(misnamed.workflowName)}, the display name GitHub reports for runs of the selected workflow ${workflow}; correct or unset DOUGH_CI_WORKFLOW_NAME.`,
    );
}

function matchingCiRuns(runs, { branch, sha, workflow }) {
  assertExpectedWorkflowName(runs, workflow);
  return runs.filter(
    (run) =>
      (!sha || run.headSha === sha) &&
      run.event === "push" &&
      run.headBranch === branch,
  );
}

export function startupCiRuns(runs) {
  const completedWithCreationTime = runs.filter(
    (run) =>
      run.status === "completed" && Number.isFinite(Date.parse(run.createdAt)),
  );
  if (!completedWithCreationTime.length) return runs;

  const newestCompleted = completedWithCreationTime.reduce((newest, run) =>
    Date.parse(run.createdAt) > Date.parse(newest.createdAt) ? run : newest,
  );
  return runs.filter(
    (run) => run.status !== "completed" || run === newestCompleted,
  );
}

// Startup-snapshot rule shared by every run acquisition: the first poll keeps
// the newest completed attempt and unfinished attempts; the older completed
// attempts it drops are history and never resurface on later polls, while a
// newer attempt of the same run does.
export function createStartupRunFilter() {
  let startupDiscovery = true;
  const historyAttempts = new Map();
  return (runs) => {
    if (!startupDiscovery)
      return runs.filter(
        (run) =>
          run.status !== "completed" ||
          !historyAttempts.get(run.databaseId)?.has(run.attempt),
      );
    startupDiscovery = false;
    const current = startupCiRuns(runs);
    for (const run of runs) {
      if (current.includes(run)) continue;
      const attempts = historyAttempts.get(run.databaseId) ?? new Set();
      historyAttempts.set(run.databaseId, attempts.add(run.attempt));
    }
    return current;
  };
}

// Bounded-history lookup for integrated-state candidates (judged in
// ci-integrated-state.mjs). Distinct from the polling acquisition above: it
// is not part of the ordinary per-poll run/failure loop. It lists only the
// observed target branch's recent push runs. `limit` bounds how far back the
// search looks; it does not track state across calls the way
// `createGitHubRunAcquisition` does.
async function discoverIntegratedCandidateRuns({
  branch,
  github,
  signal,
  limit = 100,
}) {
  return matchingCiRuns(await github.listRuns({ branch, limit }, signal), {
    branch,
    workflow: github.selector,
  });
}

function createGitHubRunAcquisition({ branch, startedAt, github }) {
  const trackedRuns = new Map();
  const startupBoundary = `<=${new Date(startedAt).toISOString()}`;
  const currentRuns = createStartupRunFilter();
  let startupDiscovery = true;

  return async (signal) => {
    const runs = await github.listRuns(
      {
        branch,
        created: startupDiscovery ? startupBoundary : undefined,
        limit: startupDiscovery ? 100 : 20,
      },
      signal,
    );
    const matching = currentRuns(
      matchingCiRuns(runs, { branch, workflow: github.selector }),
    );
    startupDiscovery = false;

    const visibleRunIds = new Set(matching.map((run) => run.databaseId));
    for (const run of matching) {
      if (run.status === "completed") trackedRuns.delete(run.databaseId);
      else trackedRuns.set(run.databaseId, run);
    }
    for (const [runId, tracked] of trackedRuns) {
      if (visibleRunIds.has(runId)) continue;
      const refreshed = {
        ...tracked,
        ...(await github.viewRun(runId, signal)),
      };
      trackedRuns.set(runId, refreshed);
      matching.push(refreshed);
    }
    for (const run of matching) {
      if (run.status === "completed") trackedRuns.delete(run.databaseId);
    }
    return matching;
  };
}

// The GitHub default as the observer reads it: runs and failures over one
// reader of GitHub Actions, asked through `gh`. Older completed runs drop out
// of `matching` once seen (createGitHubRunAcquisition's startup/observed-run
// pruning), so `discoverIntegratedCandidates` supplies the observed branch's
// bounded history as integrated-state candidates, whose current attempt
// `readCurrentAttempt` reads afresh. `pushExclusionPolicy` names the selected
// check whose published push trigger may exclude a revision
// (ci-excluded-revision.mjs).
export function createGitHubAcquisition({
  repo,
  branch,
  startedAt,
  workflow,
  gh,
  signal,
}) {
  const github = createGitHubActions({ repo, gh, workflow });
  return {
    acquireRuns: createGitHubRunAcquisition({ branch, startedAt, github }),
    acquireFailure: createGitHubFailureAcquisition({ repo, github }),
    discoverIntegratedCandidates: async () =>
      discoverIntegratedCandidateRuns({ branch, github, signal }),
    readCurrentAttempt: async (run, { jobs } = {}) =>
      readCurrentGitHubAttempt({ github, run, jobs, signal }),
    pushExclusionPolicy: { check: github.selector, context: "push" },
  };
}

// One listed candidate run's current facts for integrated-state evidence:
// its check is the selected workflow and its context the triggering event.
// Required jobs come from that current attempt; a rerun starting while they
// are read marks the facts contradicted.
async function readCurrentGitHubAttempt({ github, run, jobs, signal }) {
  const workflow = await github.workflow(signal);
  const current = await github.viewCurrentRun(run.databaseId, signal);
  const facts = {
    ...current,
    check: current.workflowId === workflow.id ? github.selector : undefined,
    context: current.event,
  };
  if (!jobs?.length) return facts;
  facts.jobs = await github.attemptJobs(
    run.databaseId,
    current.attempt,
    signal,
  );
  const after = await github.viewRun(run.databaseId, signal);
  if (
    after.attempt !== current.attempt ||
    after.status !== current.status ||
    after.conclusion !== current.conclusion
  )
    facts.contradicted = true;
  return facts;
}
