// Startup for queued, admitted (with carried edits when requested), or one-shot
// work. The CLI adapter stays in execution-start.mjs.
import { beginNativeSession } from "./execution-session-evidence.mjs";
import {
  hostedReceipt,
  refuseMovedRevision,
  requestedHostedStart,
  withdrawTake,
} from "./execution-hosted-start.mjs";
import { hostedRevisionMoved } from "./hosted-start.mjs";
import {
  maintenance,
  reportedMaintenance,
} from "./execution-start-maintenance.mjs";
import {
  confirmClaim,
  recovery,
  retainedCandidate,
  stoppedClaim,
} from "./execution-start-recovery.mjs";
import { finishCarry, parkCarriedEdits } from "./execution-start-carry.mjs";
import {
  existingClaim,
  openStart,
  prepareOneShot,
} from "./execution-start-source.mjs";
import { finishAcceptedStart } from "./execution-start-receipt.mjs";
import { startRequest } from "./execution-start-request.mjs";
import { selectAgent } from "./agent-assignments.mjs";
import {
  claimReceiptAgent,
  reselectClaimAgent,
} from "./execution-start-agent.mjs";
import { commitWorkspaceClaim } from "./workspace-publication-claim.mjs";
import { selectOwnedWorkspace } from "./workspace-publication-select.mjs";
import {
  claimMembership,
  publishClaimSha,
  publishStoryBranch,
} from "./workspace-publication-push.mjs";
import {
  backlogPath,
  fetchTrunk,
  remoteRef,
  stopped,
} from "./workspace-publication-ownership.mjs";

export async function startExecution(requestInput, environment = process.env) {
  const started = startRequest(requestInput);
  if (!started.ok) return started;
  const hosted = await requestedHostedStart(started.request, environment);
  if (!hosted.ok) return hosted;
  const opened = await openStart(hosted.request);
  const result = hostedReceipt(
    hosted.request,
    opened.stop ?? (await claimStart(opened)),
    opened,
  );
  return started.request.carry ? finishCarry(started.request, result) : result;
}

async function claimStart(opened) {
  const { request, source, origin, fetched, at } = opened;
  let { selectedSource } = opened;
  if (source.oneShot) return prepareOneShot(request, origin, fetched);
  if (selectedSource.existing && !request.retained)
    return existingClaim(request, at, selectedSource);
  // The rotation is read in the repository, which fetched trunk.
  const selection = { ...request, cwd: request.repository };
  let agent;
  if (!request.retained) {
    const chosen = await selectAgent(selection, at, backlogPath, { fetched });
    if (!chosen.ok) return chosen;
    agent = chosen.agent;
  }
  const beforeMaintenance = await maintenance(request);
  // Stops report only this compact local outcome; acceptance reports both.
  const stopMaintenance = reportedMaintenance(beforeMaintenance);
  // A carried park, validated owned draft or hosted start pins the workspace
  // selection.
  const parked = request.carry && (await parkCarriedEdits(request, fetched));
  if (parked && !parked.ok) return { ...parked, ...stopMaintenance };
  const pinned = parked || request.ownedDraft || request.hosted;
  const base = pinned ? fetched : undefined;
  const selected = await selectOwnedWorkspace({ ...request, origin, base });
  if (!selected.ok) return { ...selected, fetched, ...stopMaintenance };
  // Trunk can move between the source fetch and the workspace's base; the
  // claim names the rotation's next agent on the trunk it is built on.
  if (agent && selected.startingRevision !== fetched) {
    const { startingRevision: base, workspace, branch } = selected;
    const stop = { fetched, workspace, branch, ...stopMaintenance };
    const chosen = await selectAgent(selection, base, backlogPath, stop);
    if (!chosen.ok) return chosen;
    agent = chosen.agent;
  }
  const claimRequest = {
    ...request,
    ...selected,
    origin,
    plan: selectedSource.planTarget,
    admission: selectedSource.admission,
    backlogPath,
    candidateSha: request.retained?.candidateSha,
  };
  let checked;
  try {
    checked = await claimMembership(claimRequest);
    if (checked.ownership === "owned" && request.retained)
      await publishStoryBranch(claimRequest, checked.provenance.sha);
  } catch (error) {
    return stopped("unpublished", {
      workspace: selected.workspace,
      branch: selected.branch,
      ...stopMaintenance,
      error: error.stderr || error.message,
    });
  }
  if (checked.ownership === "owned" && request.retained) {
    return finishAcceptedStart(
      request,
      selected,
      selectedSource,
      {
        status: "resumed",
        publishedSha: checked.provenance.sha,
        candidateSha: request.retained.candidateSha,
        created: false,
        ...(await claimReceiptAgent(
          claimRequest,
          agent,
          checked.provenance.sha,
        )),
      },
      beforeMaintenance,
    );
  }
  const withdrawn = (stop) =>
    withdrawTake(request, { ...stop, ...stopMaintenance }, selected.created);
  const moved = refuseMovedRevision(request, checked.tip);
  if (moved) return withdrawn(moved);
  if (checked.ownership !== "absent") {
    return {
      ...(await stoppedClaim(claimRequest, checked)),
      ...stopMaintenance,
    };
  }
  let committed;
  try {
    committed = request.retained
      ? await retainedCandidate(request, selected)
      : await commitWorkspaceClaim({ ...claimRequest, agent });
  } catch (error) {
    return stopped("claim-failed", {
      workspace: selected.workspace,
      branch: selected.branch,
      ...stopMaintenance,
      error: error.stderr || error.message,
    });
  }
  if (!committed.ok) return { ...committed, ...stopMaintenance };
  const published = await publishClaimSha({
    ...claimRequest,
    candidateSha: committed.candidateSha,
    async recheckSource({ candidateSha }) {
      await fetchTrunk(request, request.repository);
      const refreshed = await source.read(
        request,
        remoteRef(request),
        candidateSha,
      );
      if (source.changed(refreshed, selectedSource)) {
        throw new Error(
          "selected published source changed during claim publication",
        );
      }
      // The candidate's admission, reconciled again onto newer trunk.
      if (source.admitting) selectedSource = refreshed;
    },
    reselectClaim:
      (agent || source.admitting) &&
      reselectClaimAgent(
        claimRequest,
        agent,
        (next) => {
          agent = next;
        },
        source.admitting && (() => selectedSource.admission),
      ),
  });
  if (published.status === hostedRevisionMoved) return withdrawn(published);
  if (!published.ok)
    return {
      ...published,
      ...stopMaintenance,
      recovery: {
        ...recovery(
          request,
          selected,
          published.recovery?.candidateSha ?? committed.candidateSha,
        ),
        ...published.recovery,
      },
    };
  try {
    await confirmClaim(request, selected.workspace, published.publishedSha);
    await publishStoryBranch(claimRequest, published.publishedSha);
  } catch (error) {
    return stopped("unpublished", {
      workspace: selected.workspace,
      candidateSha: published.candidateSha,
      recovery: recovery(request, selected, published.candidateSha),
      ...stopMaintenance,
      error: error.stderr || error.message,
    });
  }
  // A newly published claim or admission starts its own native session.
  beginNativeSession(selected.workspace, { story: request.identity });
  return finishAcceptedStart(
    request,
    selected,
    selectedSource,
    {
      ...published,
      created: selected.created,
      ...(await claimReceiptAgent(claimRequest, agent, published.publishedSha)),
    },
    beforeMaintenance,
  );
}
