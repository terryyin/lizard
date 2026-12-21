// The isolated preparation announcement: its commit, its push, confirmation
// from origin, and restoring the workspace when origin does not take it.
import { mkdirSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { agentIdentity } from "../../dough-product-backlog/scripts/product-backlog-agent-identity.mjs";
import { renderAgentProfile } from "../../dough-product-backlog/scripts/product-backlog-agent-profile.mjs";
import {
  profileAllocation,
  selectAgent,
} from "../../dough-execute-plan/scripts/agent-assignments.mjs";
import { hostedLaunchLine } from "../../dough-execute-plan/scripts/hosted-start.mjs";
import {
  fetchBranch,
  git,
  lsRemoteSha,
  revParse,
  tryPushExactRef,
} from "../../dough-execute-plan/scripts/publication-git.mjs";
import {
  creditDeveloper,
  DeveloperIdentityRefused,
} from "../../dough-execute-plan/scripts/workspace-agent-authorship.mjs";
import {
  backlogPath,
  isAncestor,
  remoteRef,
} from "../../dough-execute-plan/scripts/workspace-publication-ownership.mjs";
import {
  errorText,
  profilePathOf,
  recordAllocation,
  restoreAllocation,
  stop,
} from "./preparation-assignment-ownership.mjs";
import { refuseMovedRevision } from "./preparation-hosted-start.mjs";

// Commits only the new profile on top of fetched trunk, from a clean
// workspace already at that trunk; nothing else is staged.
// The agent authors it and the developer committing it is credited; an
// unusable developer throws DeveloperIdentityRefused before anything changes.
async function commitAnnouncement(request, agent) {
  const { workspace } = request;
  const identity = agentIdentity(agent.name);
  const message = await creditDeveloper(
    workspace,
    `Announce preparation: ${request.identity}\n\nPreparation-Identity: ${request.identity}\n${
      request.hosted ? hostedLaunchLine(request.hosted.input) : ""
    }`,
    identity,
  );
  const path = profilePathOf(agent.name);
  mkdirSync(dirname(join(workspace, path)), { recursive: true });
  writeFileSync(
    join(workspace, path),
    renderAgentProfile({
      name: agent.name,
      identity: request.identity,
      activity: "preparation",
      host: agent.host,
      model: agent.model,
    }),
  );
  await git(workspace, "add", "--", path);
  await git(
    workspace,
    "commit",
    "--quiet",
    `--author=${identity.agent} <${identity.email}>`,
    "-m",
    message,
  );
  const sha = await revParse(workspace, "HEAD");
  // Recorded before the push, so a rerun after a lost response recognizes
  // its own announcement instead of making a second one.
  await recordAllocation(workspace, sha);
  return { path, sha };
}

// Whether remote trunk contains `sha` and still records it as the profile's
// allocation, read from a fresh fetch and the remote's own tip.
async function acceptedOnRemote(request, ref, sha, path) {
  const { workspace, remote, target } = request;
  await fetchBranch(workspace, remote, target);
  const tip = await lsRemoteSha(remote, `refs/heads/${target}`, workspace);
  if (!tip || !(await isAncestor(workspace, sha, tip))) return false;
  return (await profileAllocation(workspace, ref, path)) === sha;
}

// Chooses a free agent on trunk `base` and commits its announcement there, or
// the stop saying why none was made.
async function makeAnnouncement(request, base) {
  const { workspace } = request;
  const chosen = await selectAgent(
    { ...request, cwd: workspace },
    base,
    backlogPath,
  );
  if (!chosen.ok) {
    const { status, error, occupied } = chosen;
    return stop(status, { error, occupied });
  }
  const { agent } = chosen;
  try {
    return {
      ok: true,
      agent,
      announced: await commitAnnouncement(request, agent),
    };
  } catch (error) {
    if (!(error instanceof DeveloperIdentityRefused)) throw error;
    return stop("developer-identity-refused", { error: error.message });
  }
}

// Offers the announcement commit to the target; true when the target refused
// it as not a fast-forward.
async function offerAnnouncement({ workspace, remote, target }, { sha }) {
  try {
    const targetRef = `refs/heads/${target}`;
    return (await tryPushExactRef(workspace, sha, remote, targetRef)).rejected;
  } catch {
    // The response is lost or refused; only the remote itself can tell.
    return false;
  }
}

// Publishes one announcement from a clean workspace at fetched trunk
// `fetched`, or offers `resumed`, one an earlier start made there, unchanged.
// Returns its `agent` and `announced` commit once the remote holds it. A stop
// puts the workspace back to `before` (`head` and recorded `allocation`),
// except while acceptance is unknown, when the commit stays to settle it.
export async function publishAnnouncement(request, fetched, before, resumed) {
  const { workspace, remote, target } = request;
  const ref = remoteRef(request);
  let base = fetched;
  const unannounced = async ({ status, ...fields }) => {
    await git(workspace, "reset", "--keep", "--quiet", before.head);
    await restoreAllocation(workspace, before.allocation);
    return stop(status, {
      workspace,
      fetched: base,
      unannounced: true,
      ...fields,
    });
  };
  let made = resumed ?? (await makeAnnouncement(request, base));
  if (!made.ok) return unannounced(made);
  const rejected = await offerAnnouncement(request, made.announced);
  // Only a local start may rebuild its announcement on another revision.
  if (rejected && !request.hosted) {
    await fetchBranch(workspace, remote, target);
    const moved = await revParse(workspace, ref);
    if (moved !== base) {
      // Trunk moved: rebuild once on it, choosing an agent again.
      await git(workspace, "reset", "--keep", "--quiet", moved);
      base = moved;
      made = await makeAnnouncement(request, base);
      if (!made.ok) return unannounced(made);
      await offerAnnouncement(request, made.announced);
    }
  }
  const { path, sha } = made.announced;
  let accepted;
  try {
    accepted = await acceptedOnRemote(request, ref, sha, path);
  } catch (error) {
    return stop("unpublished", {
      workspace,
      candidateSha: sha,
      error: `announcement acceptance is unconfirmed: ${errorText(error)}`,
    });
  }
  if (accepted) return made;
  // No coordination commit stays to be mistaken for a published one.
  return unannounced(
    refuseMovedRevision(request, await revParse(workspace, ref)) ??
      stop("unpublished", {
        error: "remote trunk did not accept the preparation announcement",
      }),
  );
}
