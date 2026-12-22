// The selected source a start reads from fetched trunk: queued work,
// admission of accepted work that no backlog list holds yet, or one-shot work.
import { readAdmissionSource } from "./execution-admission-source.mjs";
import {
  acceptedMaintenance,
  maintenance,
  reportedMaintenance,
} from "./execution-start-maintenance.mjs";
import { readPublishedExecutionSource } from "./execution-source.mjs";
import { claimMode, claimProfile } from "./execution-start-agent.mjs";
import { hostedStanding, withRetainedTake } from "./execution-hosted-start.mjs";
import { git } from "./publication-git.mjs";
import { requireOneShotStart } from "./one-shot-ownership.mjs";
import {
  defaultCheckoutReceipt,
  preparedReceipt,
  reviewChangeReceipt,
  selectedModeReceipt,
} from "./execution-start-receipt.mjs";
import { sameSelectedSource } from "./execution-start-recovery.mjs";
import { sessionPolicy, withSelectedLanding } from "./session-policy.mjs";
import { publishStoryBranch } from "./workspace-publication-push.mjs";
import {
  mainWorktreeError,
  selectDefaultCheckout,
  selectOwnedWorkspace,
} from "./workspace-publication-select.mjs";
import {
  backlogPath,
  claimProvenance,
  fetchTrunk,
  remoteOf,
  remoteRef,
  sourceStopped,
  stopped,
} from "./workspace-publication-ownership.mjs";

// A one-shot start claims nothing: it only checks how fetched trunk holds a
// supplied identity. An unlisted request, with no identity or one no backlog
// list holds, has nothing to check.
async function readOneShotSource({ repository, identity }, ref) {
  if (identity)
    await requireOneShotStart(repository, ref, identity, backlogPath);
  return {};
}

// The one-shot start: the owned workspace at fetched trunk, or the default
// checkout as it is, with nothing published. Its result goes through managed
// delivery. The default checkout is the workspace itself, so it gets no
// separate local refresh. A prepared receipt carries `landing: "auto-land"`
// when that landing was selected; without it the result waits for review.
export async function prepareOneShot(request, origin, fetched) {
  const policy = sessionPolicy(request);
  if (policy.workspace === "default-checkout") {
    const selected = await selectDefaultCheckout(request);
    if (!selected.ok) return { ...selected, fetched };
    return withSelectedLanding(
      defaultCheckoutReceipt(request, selected, fetched),
      policy,
    );
  }
  const maintained = await maintenance(request);
  const selected = await selectOwnedWorkspace({ ...request, origin });
  if (!selected.ok)
    return { ...selected, fetched, ...reportedMaintenance(maintained) };
  return withSelectedLanding(
    preparedReceipt(request, selected, maintained),
    policy,
  );
}

// `read(request, ref, candidateSha)` reads it on fetched trunk; `changed`
// tells whether a source reread during claim publication no longer supports
// the claim. An admission's source is its claim candidate once one exists (a
// resumed start's retained candidate by default), reconciled again onto the
// trunk it reads rather than drafted anew, so it only changes when the work
// has meanwhile been listed. A one-shot source publishes no claim to recheck.
export function startSource(request) {
  if (sessionPolicy(request).tracking === "one-shot")
    return { oneShot: true, read: readOneShotSource };
  if (request.admit === true)
    return {
      admitting: true,
      read: (reader, ref, candidateSha = request.retained?.candidateSha) =>
        readAdmissionSource(reader, ref, candidateSha),
      changed: (refreshed) => Boolean(refreshed.existing),
    };
  return {
    admitting: false,
    read: readPublishedExecutionSource,
    changed: (refreshed, selected) => !sameSelectedSource(refreshed, selected),
    // A resumed claim's source must still be the one its claim was built on.
    async retainedBasis(reader, selected) {
      const original = await readPublishedExecutionSource(
        reader,
        reader.retained.startingRevision,
      );
      const comparison = selected.publishedClaimOwned
        ? [original, selected].map((source) => ({
            ...source,
            selectedSource: source.selectedSourceWithoutDependencies,
          }))
        : [original, selected];
      if (!sameSelectedSource(...comparison))
        throw new Error(
          "selected published source changed since retained claim basis",
        );
    },
  };
}

// The request with the concrete mode a `--mode plan` start selected: the
// mode an existing or retained claim recorded, which a later plan decision
// never switches, else the new claim's published plan decision, else Story
// Branch Mode. Branch names never decide it.
export async function selectedMode(request, source) {
  if (request.mode !== "plan") return request;
  const [checkout, claimSha] = request.retained
    ? [request.workspace, request.retained.candidateSha]
    : [request.repository, source.claim?.sha];
  const recorded =
    claimSha &&
    (await claimMode(checkout, claimSha, request.identity, backlogPath));
  const mode = recorded ?? source.decidedMode ?? "story-branch";
  return { ...request, mode, planSelected: true };
}

// Publishes the story branch a claim recorded when its own push was lost.
async function recoverStoryBranch(request, sha) {
  const { repository: workspace, identity } = request;
  const profile = await claimProfile(workspace, sha, identity, backlogPath);
  if (!profile) return;
  const { mode, branch } = profile;
  await publishStoryBranch({ ...request, workspace, mode, branch }, sha);
}

// Work already Taken continues under the claim this publisher already holds:
// an admission of it, or an ordinary start once its published preparation
// supports execution. Any other claim is refused. No second claim is published;
// confirmed admission may finish local draft reconciliation and refresh. The
// source reports the claim when it already read that provenance.
export async function existingClaim(request, ref, source = {}) {
  const provenance =
    "claim" in source
      ? source.claim
      : await claimProvenance(
          request.repository,
          ref,
          request.identity,
          backlogPath,
        );
  if (provenance?.publisher !== request.publisherId)
    return stopped("conflict", {
      ownership: provenance?.publisher ? "other" : "ambiguous",
      provenance,
      error: "selected identity is already Taken under another claim",
    });
  if (request.hosted) {
    try {
      await recoverStoryBranch(request, provenance.sha);
    } catch (error) {
      return stopped("unpublished", {
        publishedSha: provenance.sha,
        error: `the claim's story branch is unconfirmed: ${error.stderr || error.message}`,
      });
    }
  }
  return {
    ok: true,
    status: "existing",
    publishedSha: provenance.sha,
    created: false,
    ...selectedModeReceipt(request),
    ...(request.plan || !source.planTarget ? {} : { plan: source.planTarget }),
    ...reviewChangeReceipt(source),
    ...reportedMaintenance(await acceptedMaintenance(request, provenance.sha)),
  };
}

// Reads what a start stands on: the fetched target `fetched`, its revision or
// ref `at` to read from, and the selected source there, with the request's
// concrete mode; or `{ stop }`.
export async function openStart(requested) {
  let request = requested;
  if (!request.retained && !request.defaultMain) {
    const error = await mainWorktreeError(request.workspace);
    if (error) return { stop: stopped("invalid-request", { error }) };
  }
  request = await withRetainedTake(request);
  const source = startSource(request);
  let fetched;
  try {
    const { repository } = request;
    const remote = remoteOf(request);
    const origin = (
      await git(repository, "remote", "get-url", remote)
    ).stdout.trim();
    fetched = await fetchTrunk(request, repository);
    const { stop, revisions } = await hostedStanding(request, fetched);
    if (stop) return { stop, fetched };
    // A hosted start reads only the revision it checked.
    const at = request.hosted ? fetched : remoteRef(request);
    const selectedSource = await source.read(request, at);
    if (request.retained) await source.retainedBasis?.(request, selectedSource);
    request = await selectedMode(request, selectedSource);
    return { request, source, selectedSource, origin, fetched, at, revisions };
  } catch (error) {
    const message = error.stderr || error.message;
    return { stop: sourceStopped(error, { error: message }), fetched };
  }
}
