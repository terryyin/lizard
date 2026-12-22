// A preparation started on a cloud host: its announcement stands exactly on
// the published revision the launch verified, or the start is refused with
// the workspace and origin as they were. Every function is a no-op for a
// local start, whose request carries no `hosted`.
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
} from "../../dough-execute-plan/scripts/hosted-start.mjs";
import {
  git,
  revParse,
} from "../../dough-execute-plan/scripts/publication-git.mjs";
import { errorText, stop } from "./preparation-assignment-ownership.mjs";

const refused = ({ workspace }, problems, input) =>
  stop(hostedStartRefused, {
    workspace,
    ...hostedProblemFields(problems, input),
  });

// The request with its usable hosted start as `hosted` (`{ input }`, or
// `{ problems, missing }` when this hosted process was given none), or the
// stop for an input that is unusable or meant for another request or
// repository. `repository` is the checkout this start reads; without one, the
// workspace selection refuses the request itself.
export async function requestedHostedStart(request, repository, environment) {
  const hosted = await matchHostedStart(
    request.hostedStart,
    { ...request, workflow: "refinement" },
    environment,
    { repository, remote: request.remote },
  );
  if (!hosted) return { ok: true, request };
  if (hosted.problems && !hosted.missing)
    return refused(request, hosted.problems, hosted.input);
  return { ok: true, request: { ...request, hosted } };
}

// The stop for a new announcement in a hosted process given no input.
export function refuseMissingInput(request) {
  return request.hosted?.missing
    ? refused(request, request.hosted.problems)
    : undefined;
}

// The stop for a target whose fetched tip `observed` is not the requested
// revision.
export function refuseMovedRevision(request, observed) {
  const moved = movedRevisionFields(
    request.hosted?.input,
    observed,
    `${request.remote}/${request.target}`,
    "no preparation was announced",
  );
  return (
    moved &&
    stop(hostedRevisionMoved, { workspace: request.workspace, ...moved })
  );
}

// For the published assignment `own` this workspace holds: the revisions its
// hosted start recorded, or the stop for an input made for another start.
export async function contradictedClaim(request, own) {
  if (!request.hosted) return {};
  const { input } = request.hosted;
  const { revisions, problems } = await matchHostedClaim(
    request.workspace,
    own.allocation,
    input,
    "this workspace's assignment",
  );
  return problems.length > 0
    ? { refusal: refused(request, problems, input) }
    : { revisions };
}

// The unconfirmed announcement `found` as one this hosted start can push
// again unchanged, or undefined: the workspace still stands cleanly on it and
// it was made for this launch at the requested revision, still the tip `base`.
export async function resumableAnnouncement(request, found, base) {
  const input = request.hosted?.input;
  if (!input || found.state !== "unconfirmed" || base !== input.revision)
    return undefined;
  const { workspace } = request;
  const { allocation: sha, path, profile } = found.own;
  if (!(await isHostedClaimOf(workspace, sha, input))) return undefined;
  if ((await revParse(workspace, "HEAD")) !== sha) return undefined;
  if ((await git(workspace, "status", "--porcelain")).stdout !== "")
    return undefined;
  return { ok: true, agent: profile, announced: { path, sha } };
}

// `result` naming the requested and observed revisions of a hosted start,
// where the result does not already.
export function hostedReceipt(request, result) {
  const announced = result.ok || result.candidateSha;
  const input = request.hosted?.input;
  return withHostedRevisions(input, result, announced, result.fetched);
}

// Removes what this start created for its refused announcement, or returns
// why it remains.
export async function removeSpentWorkspace(
  { workspace },
  repository,
  selection,
) {
  try {
    await removeCreatedWorkspace(repository, { workspace, ...selection });
    return undefined;
  } catch (error) {
    return { cleanupError: errorText(error) };
  }
}
