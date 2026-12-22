// Publishes a queued story's preparation announcement before substantive
// preparation, or continues the workspace's existing one, first creating a
// missing workspace at fetched trunk. The announcement commit adds only the
// assignment profile; the draft stays in the workspace. A local start rebuilds
// its announcement when trunk moves; a hosted start is refused instead.
import { agentIdentity } from "../../dough-product-backlog/scripts/product-backlog-agent-identity.mjs";
import { beginNativeSession } from "../../dough-execute-plan/scripts/execution-session-evidence.mjs";
import { maintenance } from "../../dough-execute-plan/scripts/execution-start-maintenance.mjs";
import { fastForwardToFetchedTrunk } from "../../dough-execute-plan/scripts/maintain-default-checkout.mjs";
import {
  git,
  revParse,
} from "../../dough-execute-plan/scripts/publication-git.mjs";
import { configureAgentAuthorship } from "../../dough-execute-plan/scripts/workspace-agent-authorship.mjs";
import { refinementSessionWorkflow } from "../../dough-execute-plan/scripts/session-record.mjs";
import { remoteRef } from "../../dough-execute-plan/scripts/workspace-publication-ownership.mjs";
import {
  contradictedClaim,
  hostedReceipt,
  refuseMissingInput,
  refuseMovedRevision,
  removeSpentWorkspace,
  requestedHostedStart,
  resumableAnnouncement,
} from "./preparation-hosted-start.mjs";
import {
  assignedElsewhereError,
  assignmentFields,
  heldAsExpected,
  recordedAllocation,
  restoreAllocation,
  stop,
  workspaceAssignment,
} from "./preparation-assignment-ownership.mjs";
import { requestOf } from "./preparation-assignment-request.mjs";
import { recoverUnannounced } from "./preparation-assignment-unannounced.mjs";
import {
  fetchQueuedTrunk,
  preparationRepository,
  selectPreparationWorkspace,
} from "./preparation-assignment-trunk.mjs";
import { publishAnnouncement } from "./preparation-announcement.mjs";

// Drops an announcement a stopped earlier run left in the workspace that
// trunk never took, restoring the workspace it was built from.
async function dropUnconfirmed(workspace, found) {
  const { allocation } = found.own;
  if ((await revParse(workspace, "HEAD")) !== allocation) return;
  if ((await git(workspace, "status", "--porcelain")).stdout !== "") return;
  await git(workspace, "reset", "--keep", "--quiet", `${allocation}^`);
  await restoreAllocation(workspace, undefined);
}

export async function startPreparation(input, environment) {
  const requested = requestOf("start", input);
  if (!requested.ok) return requested;
  const { repository } = preparationRepository(requested.request);
  const started = await requestedHostedStart(
    requested.request,
    repository,
    environment,
  );
  if (!started.ok) return started;
  const { request } = started;
  const selected = await selectPreparationWorkspace(request);
  if (!selected.ok) return hostedReceipt(request, selected);
  const { selection } = selected;
  const result = hostedReceipt(request, await announce(request));
  if (!selection) return result;
  // A refused hosted start leaves nothing it created; an announcement whose
  // acceptance is still unknown keeps the workspace that can settle it.
  const spent = request.hosted && !result.ok && !result.candidateSha;
  const kept =
    spent && (await removeSpentWorkspace(request, repository, selection));
  if (spent && !kept) return result;
  return { ...result, selection, ...kept };
}

async function announce(request) {
  const { workspace } = request;
  const ref = remoteRef(request);
  const trunk = await fetchQueuedTrunk(workspace, request);
  if (!trunk.ok) return trunk;
  const base = trunk.fetched;
  const recorded = recordedAllocation(workspace);
  const found = await workspaceAssignment(request, ref, recorded);
  // A hosted session with no input may only continue what it already holds.
  if (found.state !== "held") {
    const missing = refuseMissingInput(request);
    if (missing) return missing;
  }
  if (request.continueOnly) {
    const matches = heldAsExpected(request, found);
    const recovered =
      found.state === "none" &&
      !found.assigned &&
      (await recoverUnannounced(request, ref, await recorded));
    if (!matches && !recovered)
      return stop("continuation-refused", {
        workspace,
        error:
          "the retained preparation's exact local allocation and published ownership could not be verified; no announcement was made",
      });
  }
  if (found.state === "held") {
    const { refusal, revisions } = await contradictedClaim(request, found.own);
    if (refusal) return refusal;
    await configureAgentAuthorship(workspace, agentIdentity(found.own.name));
    return {
      ok: true,
      status: "continued",
      ...assignmentFields(request, found.own),
      workspace,
      fetched: base,
      ...revisions,
    };
  }
  if (found.assigned)
    return stop("workspace-assigned-elsewhere", {
      workspace,
      fetched: base,
      ...assignmentFields(found.assigned.profile, found.assigned),
      error: assignedElsewhereError,
    });
  // Only dropping an unconfirmed announcement changes the record.
  let previous = await recorded;
  // Origin may still receive an announcement whose push went unanswered, so a
  // hosted retry offers that same commit again instead of a second one.
  const resumed = await resumableAnnouncement(request, found, base);
  if (found.state === "unconfirmed" && !resumed) {
    await dropUnconfirmed(workspace, found);
    previous = await recordedAllocation(workspace);
  }
  const moved = refuseMovedRevision(request, base);
  if (moved) return moved;
  // What a refused announcement puts back. A resumed one was built on `base`
  // with nothing recorded.
  const before = resumed
    ? { head: base, allocation: undefined }
    : { head: await revParse(workspace, "HEAD"), allocation: previous };
  if (!resumed) {
    // Refresh's eligibility on the workspace's own branch: only a fast-forward
    // to fetched trunk, or already being there, continues.
    const { reason } = await fastForwardToFetchedTrunk(workspace, base);
    if (reason)
      return stop("workspace-not-isolated", {
        workspace,
        fetched: base,
        error: `a new announcement needs a workspace that fast-forwards to fetched trunk (${reason}); nothing was published`,
      });
  }
  const published = await publishAnnouncement(request, base, before, resumed);
  if (!published.ok) return published;
  const { agent, announced } = published;
  const authorship = await configureAgentAuthorship(
    workspace,
    agentIdentity(agent.name),
  );
  // A new announcement starts a new native session; a continued one keeps it.
  beginNativeSession(workspace, {
    story: request.identity,
    workflow: refinementSessionWorkflow,
  });
  const refresh = await maintenance(request);
  return {
    ok: true,
    status: "announced",
    ...assignmentFields(request, {
      name: agent.name,
      path: announced.path,
      allocation: announced.sha,
      profile: agent,
    }),
    publishedSha: announced.sha,
    workspace,
    workspaceAuthorship: authorship,
    refresh,
  };
}
