import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { gitExecutable } from "../../dough-execute-plan/scripts/git-executable.mjs";
import {
  exec,
  execWithInput,
  git,
  resolveCommitId,
} from "../../dough-execute-plan/scripts/publication-git.mjs";
import { publishExactCandidate } from "../../dough-execute-plan/scripts/publication-loop.mjs";
import { isAncestor } from "../../dough-execute-plan/scripts/workspace-publication-ownership.mjs";
import { reorderQueue } from "./product-backlog-place.mjs";
import { BacklogError } from "./product-backlog-refusal.mjs";

/**
 * @typedef {{status: "accepted", revision: string} | {status: "incoming"} |
 *   {status: "failed", message: string} |
 *   {status: "uncertain", message: string, workspace: string, candidate: string}} Publication
 */

const invalidBase =
  "Cannot verify the original backlog on this branch. Refresh the Board and start a new edit.";

async function regularFile(workspace, revision, path) {
  const { stdout } = await git(
    workspace,
    "--literal-pathspecs",
    "ls-tree",
    "-z",
    revision,
    "--",
    path,
  );
  const match = /^(100644|100755) blob ([a-f0-9]+)\t/.exec(stdout);
  if (match && stdout.slice(match[0].length) === `${path}\0`) {
    return { mode: match[1], blob: match[2] };
  }
}

// Read and write Git objects directly. A checkout could apply filters or follow
// links, and the published document must preserve every non-queue byte.
async function reorderedCommit(cwd, parent, path, file, identities) {
  const executable = await gitExecutable({ cwd });
  const { stdout } = await exec(executable, ["cat-file", "blob", file.blob], {
    cwd,
    encoding: "buffer",
  });
  const source = new TextDecoder("utf-8", {
    fatal: true,
    ignoreBOM: true,
  }).decode(stdout);
  const order = reorderQueue(source, identities);
  if (!order.changed) {
    return null;
  }

  const blob = await execWithInput(
    executable,
    ["hash-object", "-w", "--stdin"],
    { cwd },
    order.source,
  );
  await git(cwd, "read-tree", parent);
  await git(
    cwd,
    "update-index",
    "--cacheinfo",
    file.mode,
    blob.stdout.trim(),
    path,
  );
  const tree = (await git(cwd, "write-tree")).stdout.trim();
  const commit = await git(
    cwd,
    "commit-tree",
    tree,
    "-p",
    parent,
    "-m",
    "Reorder backlog stories",
  );
  const candidate = commit.stdout.trim();
  await git(cwd, "update-ref", "refs/heads/reorder", candidate);
  return candidate;
}

async function publish(
  workspace,
  { origin, branch, backlogPath, baseRevision, identities, credentialHelper },
) {
  const targetRef = `refs/heads/${branch}`;
  const format = baseRevision.length === 64 ? "sha256" : "sha1";
  await git(workspace, "init", `--object-format=${format}`);
  await git(workspace, "check-ref-format", targetRef);
  if (credentialHelper) {
    const addHelper = (value) =>
      git(workspace, "config", "--add", "credential.helper", value);
    await addHelper("");
    await addHelper(credentialHelper);
    await git(workspace, "config", "credential.interactive", "false");
  }
  await git(
    workspace,
    "remote",
    "add",
    "--no-tags",
    "-t",
    branch,
    "origin",
    origin,
  );

  let candidate;
  let parent;
  const uncertain = () => ({
    status: "uncertain",
    message:
      "Could not confirm the push. Check the published backlog before retrying.",
    workspace,
    candidate,
  });
  try {
    const result = await publishExactCandidate({
      workspace,
      remote: "origin",
      targetRef,
      retryRejected: true,
      async prepareCandidate({ attempt, remoteTip }) {
        if (
          !remoteTip ||
          (await resolveCommitId(workspace, baseRevision)).commit !==
            baseRevision ||
          !(await isAncestor(workspace, baseRevision, remoteTip))
        ) {
          return { stop: { status: "failed", message: invalidBase } };
        }
        const base = await regularFile(workspace, baseRevision, backlogPath);
        if (!base) {
          return { stop: { status: "failed", message: invalidBase } };
        }
        const current = await regularFile(workspace, remoteTip, backlogPath);
        if (current?.blob !== base.blob) {
          return { stop: { status: "incoming" } };
        }

        // The second fetch classifies a rejection. Only the developer retries.
        if (attempt) {
          const message =
            parent === remoteTip
              ? "Origin rejected the push. Check branch permissions before retrying."
              : "The branch advanced during Save. Retry to publish on the new revision.";
          return { stop: { status: "failed", message } };
        }
        parent = remoteTip;
        candidate = await reorderedCommit(
          workspace,
          parent,
          backlogPath,
          current,
          identities,
        );
        return candidate ? { candidate } : { alreadyPublished: true };
      },
      acceptsFetchedCandidate: (commit, tip) =>
        isAncestor(workspace, commit, tip),
    });
    if (result.stop) {
      return result.stop;
    }
    if (result.acceptedTip) {
      return { status: "accepted", revision: candidate ?? result.acceptedTip };
    }
    if (candidate) {
      return uncertain();
    }
    throw result.timeout.error;
  } catch (error) {
    if (candidate) {
      return uncertain();
    }
    throw error;
  }
}

/**
 * The host supplies the verified origin URL, short branch name and repository
 * path and optional trusted credential helper. Only the pinned revision and
 * requested order come from the edit.
 * @param {{origin: string, branch: string, backlogPath: string,
 *   baseRevision: string, identities: readonly string[], credentialHelper?: string}} request
 * @returns {Promise<Publication>}
 */
export async function publishBacklogOrder(request) {
  if (!/^(?:[a-f0-9]{40}|[a-f0-9]{64})$/.test(request.baseRevision)) {
    return { status: "failed", message: invalidBase };
  }
  // An inherited Git override could divert writes to the caller's repository.
  if (
    [
      "GIT_DIR",
      "GIT_WORK_TREE",
      "GIT_INDEX_FILE",
      "GIT_COMMON_DIR",
      "GIT_OBJECT_DIRECTORY",
    ].some((key) => process.env[key] !== undefined)
  ) {
    return {
      status: "failed",
      message: "Clear Git repository overrides before saving.",
    };
  }

  let workspace;
  let result;
  try {
    workspace = await mkdtemp(join(tmpdir(), "dough-backlog-"));
    result = await publish(workspace, request);
    return result;
  } catch (error) {
    return { status: "failed", message: failureMessage(error) };
  } finally {
    if (workspace && result?.status !== "uncertain") {
      // Cleanup cannot change an already confirmed publication.
      await rm(workspace, { recursive: true, force: true }).catch((error) =>
        process.emitWarning(error),
      );
    }
  }
}

function failureMessage(error) {
  if (error instanceof BacklogError) {
    return error.refusal;
  }
  // Raw Git errors can include the authenticated URL.
  if (error.cmd?.includes("git fetch")) {
    return "Cannot fetch the published branch. Check the connection and Git access, then retry.";
  }
  if (error.cmd?.includes("git commit-tree")) {
    return "Could not commit the reorder. Check your Git author and signing configuration, then retry.";
  }
  if (error.code === "ERR_ENCODING_INVALID_ENCODED_DATA") {
    return "The backlog must be valid UTF-8 before reordering.";
  }
  return "Could not prepare the reorder. Check the project settings and local Git workspace, then retry.";
}
