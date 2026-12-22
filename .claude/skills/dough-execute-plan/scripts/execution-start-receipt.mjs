// The accepted start result: publication and recovery coordinates, what the
// command resolved beyond its invocation, and local maintenance reported
// separately. Unchanged invocation context is not echoed back.
import {
  acceptedMaintenance,
  reportedMaintenance,
} from "./execution-start-maintenance.mjs";
import { remoteOf } from "./workspace-publication-ownership.mjs";

// Initial publication and an existing claim forward the same observed fact.
// Absence stays omitted; explicit false clears a retained change indication.
export function reviewChangeReceipt(source) {
  const changedSinceReview = source.preparation?.assessment.changedSinceReview;
  return changedSinceReview === undefined ? {} : { changedSinceReview };
}

// A `--mode plan` start reports the mode it selected; an explicit mode is
// invocation context and is not echoed back.
export function selectedModeReceipt(request) {
  return request.planSelected ? { mode: request.mode } : {};
}

// Call only after publication and ownership are confirmed. Fresh and resumed
// starts finish the same draft reconciliation before reporting maintenance.
export async function finishAcceptedStart(
  request,
  selected,
  source,
  publication,
  beforeMaintenance,
) {
  const afterMaintenance = await acceptedMaintenance(
    request,
    publication.publishedSha,
  );
  return {
    ok: true,
    status: publication.status,
    ...selectedModeReceipt(request),
    publishedSha: publication.publishedSha,
    // Resume flags take both SHAs, even when they match.
    startingRevision: selected.startingRevision,
    candidateSha: publication.candidateSha,
    ...(publication.agent ? { agent: publication.agent } : {}),
    ...(publication.workspaceAuthorship === "not-configured"
      ? { workspaceAuthorship: publication.workspaceAuthorship }
      : {}),
    ...(request.remote ? {} : { remote: remoteOf(request) }),
    ...(request.plan || !source.planTarget ? {} : { plan: source.planTarget }),
    ...reviewChangeReceipt(source),
    // The drafted canonical files this admission published from the
    // originating checkout; accepted maintenance withdraws unchanged drafts.
    ...(source.admission
      ? { admitted: source.admission.files.map(({ path }) => path) }
      : {}),
    created: publication.created ?? selected.created,
    ...reportedMaintenance(afterMaintenance, beforeMaintenance),
  };
}

// A prepared one-shot start: the owned workspace's fetched-trunk base, which
// the result's managed delivery takes as its previously published base.
// Nothing was published.
export function preparedReceipt(request, selected, maintained) {
  return {
    ok: true,
    status: "prepared",
    startingRevision: selected.startingRevision,
    ...(request.remote ? {} : { remote: remoteOf(request) }),
    created: selected.created,
    ...reportedMaintenance(maintained),
  };
}

// A prepared one-shot start in the default checkout: the selected checkout's
// role, path, target branch, and actual HEAD as `startingRevision` (which may
// hold local commits and sits beside any uncommitted content), and the
// fetched trunk it was checked against. Nothing was created, refreshed, or
// published.
export function defaultCheckoutReceipt(request, selected, fetched) {
  return {
    ...selected,
    status: "prepared",
    fetched,
    ...(request.remote ? {} : { remote: remoteOf(request) }),
  };
}
