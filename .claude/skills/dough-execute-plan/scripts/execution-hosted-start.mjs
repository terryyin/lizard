// An execution started on a cloud host: its Take stands exactly on the
// published revision the launch verified and works on a story branch, or the
// start is refused with nothing claimed. Every function is a no-op for a
// local start, whose request carries no `hosted`.
import { existsSync } from "node:fs";
import {
  hostedProblemFields,
  hostedRevisionMoved,
  hostedStartRefused,
  isHostedClaimOf,
  matchHostedClaim,
  matchHostedStart,
  movedRevisionFields,
  removeCreatedWorkspace,
  withHostedRevisions,
} from "./hosted-start.mjs";
import { planModeDecisions } from "./plan-execution-mode.mjs";
import {
  git,
  lsRemoteSha,
  managementContext,
  revParse,
  verifyRef,
} from "./publication-git.mjs";
import { sessionPolicy } from "./session-policy.mjs";
import {
  backlogPath,
  claimProvenance,
  createdForRef,
  remoteOf,
  remoteRef,
  stopped,
  trailers,
} from "./workspace-publication-ownership.mjs";

const refused = (problems, input) =>
  stopped(hostedStartRefused, hostedProblemFields(problems, input));

// The request with its hosted start as `hosted` (`{ input }`, or
// `{ problems, missing }` when this hosted process was given none), or the
// stop for an unusable or contradicting one. One-shot work claims nothing.
export async function requestedHostedStart(request, environment) {
  if (sessionPolicy(request).tracking === "one-shot")
    return { ok: true, request };
  const hosted = await matchHostedStart(
    request.hostedStart,
    { ...request, workflow: "execution" },
    environment,
    { repository: request.repository, remote: remoteOf(request) },
  );
  if (!hosted) return { ok: true, request };
  const disallowed = [];
  if (request.admit === true)
    disallowed.push({
      field: "--admit",
      error: "is not available here; hosted work starts from a queued story",
    });
  if (request.mode === "trunk")
    disallowed.push({
      field: "--mode",
      error: "is trunk, but hosted work always uses a story branch",
    });
  // Only a claim this publisher already holds can make up for missing input.
  if (disallowed.length > 0 || (hosted.problems && !hosted.missing))
    return refused([...(hosted.problems ?? []), ...disallowed], hosted.input);
  return { ok: true, request: { ...request, hosted } };
}

// Refuses, as a source error, a plan that decides anything but Story Branch
// Mode, also when it contradicts itself.
export function requireStoryBranchPlan({ hosted }, plan) {
  const decisions = planModeDecisions(plan);
  if (!hosted || decisions.every((mode) => mode === "story-branch")) return;
  const decided = decisions.join(" and ");
  const error = `the published plan decides ${decided} mode, but hosted work always uses a story branch; revise and publish the plan's Current decisions`;
  const { status, ...fields } = refused(
    [{ field: "--mode", error }],
    hosted.input,
  );
  throw Object.assign(new Error(fields.error), { status, fields });
}

// Whether commit `sha` is the Take this hosted start's launch made.
async function isOwnTake({ workspace, hosted, ...request }, sha) {
  const format = "--format=%B";
  const message = (await git(workspace, "log", "-1", format, sha)).stdout;
  const { publisher, identity } = trailers(message);
  return (
    publisher === request.publisherId &&
    identity === request.identity &&
    isHostedClaimOf(workspace, sha, hosted.input)
  );
}

// The request continuing the Take an earlier run of this command left in the
// workspace, as if resumed with its recovery coordinates.
export async function withRetainedTake(request) {
  const { workspace, branch, hosted } = request;
  if (!hosted?.input || request.retained || !existsSync(workspace))
    return request;
  try {
    const candidateSha = await revParse(workspace, "HEAD");
    if (!(await isOwnTake(request, candidateSha))) return request;
    const startingRevision = hosted.input.revision;
    const retained = { workspace, branch, startingRevision, candidateSha };
    return { ...request, retained };
  } catch {
    // Workspace selection reports a path that is no usable checkout.
    return request;
  }
}

// The stop for a target whose tip `observed` is not the requested revision.
export function refuseMovedRevision(request, observed) {
  const moved = movedRevisionFields(
    request.hosted?.input,
    observed,
    remoteRef(request),
    "no work was taken",
  );
  return moved && stopped(hostedRevisionMoved, moved);
}

// Whether this start may go on from the fetched target `fetched`: `{ stop }`,
// or the `{ revisions }` of the claim its publisher already holds there.
export async function hostedStanding(request, fetched) {
  const { hosted, repository, retained } = request;
  if (!hosted) return {};
  const { input } = hosted;
  const held = await claimProvenance(
    repository,
    fetched,
    request.identity,
    backlogPath,
  );
  if (held?.publisher && held.publisher === request.publisherId) {
    const { revisions, problems } = await matchHostedClaim(
      repository,
      held.sha,
      input,
      "this publisher's claim",
    );
    return problems.length > 0
      ? { stop: refused(problems, input) }
      : { revisions };
  }
  if (hosted.missing) return { stop: refused(hosted.problems) };
  const moved = refuseMovedRevision(request, fetched);
  if (moved) return { stop: await withdrawTake(request, moved) };
  if (retained && !(await isOwnTake(request, retained.candidateSha))) {
    const error = "is not this launch's Take on the requested revision";
    return { stop: refused([{ field: "--candidate-sha", error }], input) };
  }
  const ref = `refs/heads/${request.branch}`;
  if (await lsRemoteSha(remoteOf(request), ref, repository)) {
    const error = `${request.branch} already exists on ${remoteOf(request)}`;
    return { stop: refused([{ field: "--branch", error }], input) };
  }
  return {};
}

// `stop` once nothing of the refused start is left to land: its clean
// workspace goes back to the requested revision, and is removed with its
// branch when this start, or the earlier run it retries, created it.
export async function withdrawTake(request, stop, created = false) {
  const { workspace, branch, hosted, identity } = request;
  const { revision } = hosted.input;
  if (!existsSync(workspace)) return stop;
  try {
    const head = await revParse(workspace, "HEAD");
    if ((await git(workspace, "status", "--porcelain")).stdout !== "")
      return stop;
    let ours = created;
    if (head !== revision) {
      if (!(await isOwnTake(request, head))) return stop;
      const record = await verifyRef(workspace, createdForRef(identity));
      ours ||= record.stdout.trim() === revision;
      await git(workspace, "reset", "--keep", "--quiet", revision);
    }
    const current = await git(workspace, "branch", "--show-current");
    if (!ours || current.stdout.trim() !== branch) return stop;
    await removeCreatedWorkspace(await managementContext(workspace), {
      workspace,
      branch,
      startingRevision: revision,
    });
    return stop;
  } catch (error) {
    return { ...stop, cleanupError: error.stderr || error.message };
  }
}

// `result` naming the requested and observed revisions of a hosted start, or
// the `revisions` of the claim a start without input continued.
export function hostedReceipt(request, result, { fetched, revisions }) {
  const input = request.hosted?.input;
  if (!input) return { ...revisions, ...result };
  const taken =
    result.ok || result.candidateSha || result.recovery?.candidateSha;
  return withHostedRevisions(input, result, taken, fetched);
}
