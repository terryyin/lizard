import { writeFileSync } from "node:fs";
import { join } from "node:path";
import { readMailbox } from "./ci-mailbox-location.mjs";
import { awaitRevision, revisionWaitDeadlineMs } from "./ci-mailbox-await.mjs";
import {
  completionState,
  completionExpired,
} from "./ci-mailbox-completion-state.mjs";
import {
  freshPendingRevision,
  readRevisionCoverage,
} from "./ci-mailbox-revision-records.mjs";
import {
  readDeliveryProgress,
  readMailboxEvents,
  readWorkerIdentity,
  recordLostTerminalResult,
  terminalResultDeadline,
  terminalResultDeadlineCode,
  waitForTerminalResult,
  workerLossReason,
} from "./ci-mailbox-store.mjs";
import {
  awaitMailboxWorkerExit,
  checkMailboxWorkerLiveness,
  terminateMailboxWorker,
} from "./ci-mailbox-worker-process.mjs";
import { observationChain } from "./ci-mailbox-predecessors.mjs";

export function requestMailboxStop(directory, options = {}) {
  readMailbox(directory, options.root, options.storage);
  writeFileSync(join(directory, "stop"), "", { mode: 0o600 });
}

// Aborts once the recorded worker has exited. Only that worker publishes the
// terminal result, always before it exits, so a stop need not wait out its
// deadline for a worker that is already gone. A live PID running another
// command (unknown identity) is not a departure: the deadline stays in charge.
function watchWorkerDeparture(directory, readCommand) {
  const departed = new AbortController();
  let identity;
  try {
    identity = readWorkerIdentity(directory);
  } catch (error) {
    if (error.code !== "ENOENT") throw error;
    return { signal: departed.signal, close: () => undefined };
  }
  const check = () => {
    try {
      if (
        checkMailboxWorkerLiveness(identity, directory, { readCommand }) ===
        "dead"
      )
        departed.abort();
    } catch {
      // An unreadable process table leaves the lifecycle deadline in charge.
    }
  };
  const timer = setInterval(check, 50);
  check();
  return { signal: departed.signal, close: () => clearInterval(timer) };
}

export async function stopMailbox(directory, options = {}) {
  requestMailboxStop(directory, options);
  const { readCommand } = options;
  const departure = watchWorkerDeparture(directory, readCommand);
  let terminal;
  try {
    terminal = await waitForTerminalResult(directory, {
      deadline: AbortSignal.any([terminalResultDeadline(), departure.signal]),
    });
  } catch (error) {
    if (error.code !== terminalResultDeadlineCode) throw error;
  } finally {
    departure.close();
  }
  if (terminal) {
    try {
      await awaitMailboxWorkerExit(readWorkerIdentity(directory), directory, {
        readCommand,
      });
    } catch (error) {
      if (error.code !== "ENOENT") throw error;
    }
    return terminal;
  }
  // Read before terminating, which itself ends the worker.
  const departed = departure.signal.aborted;
  await terminateMailboxWorker(readWorkerIdentity(directory), directory, {
    readCommand,
  });
  return recordLostTerminalResult(
    directory,
    departed ? workerLossReason : undefined,
  );
}

function unreadActionableFailures(directory) {
  return observationChain(directory).flatMap((observer) => {
    const { deliveredThrough } = readDeliveryProgress(observer);
    return readMailboxEvents(observer, deliveredThrough)
      .map((record) => record.event)
      .filter((event) => event?.type === "CI_FAILURE");
  });
}

function shutdownConfirmed(directory, terminal, { readCommand } = {}) {
  try {
    const liveness = checkMailboxWorkerLiveness(
      readWorkerIdentity(directory),
      directory,
      { readCommand },
    );
    if (liveness !== "dead")
      return {
        status: "unconfirmed",
        limitation:
          liveness === "alive"
            ? "observer_still_running"
            : "observer_liveness_unknown",
        terminal,
      };
  } catch (error) {
    if (error.code !== "ENOENT")
      return {
        status: "unconfirmed",
        limitation: String(error).slice(0, 600),
        terminal,
      };
  }
  return { status: "confirmed", terminal };
}

// One read of the applicable wait's current outcome, without waiting.
const revisionSnapshot = (directory, sha, options) =>
  awaitRevision(directory, sha, {
    ...options,
    deadlineMs: 1,
    cancellation: AbortSignal.abort(),
  });

// Caller-qualified evidence (`options.excluded`) completes a revision only
// while its live observer's exact coverage holds no attempt or verdict; the
// receipt keeps that exact state beside it. Exact evidence always wins.
async function excludedCompletion(directory, sha, options) {
  if (!options.excluded) return;
  const snapshot = await revisionSnapshot(directory, sha, options);
  const exact = snapshot.effectiveEvidence;
  if (
    snapshot.unresolvedReason !== "wait_cancelled" ||
    exact.source !== "exact" ||
    exact.integrated ||
    exact.revision.state !== "undiscovered"
  )
    return;
  const { requestedSha, target } = snapshot;
  const effectiveEvidence = { ...options.excluded, exact: exact.revision };
  return { requestedSha, target, effectiveEvidence, verdict: "success" };
}

// Thin completion composition: reuse the read-only applicable wait, then shut
// down only when that wait's outcome permits ending observation. Failure and
// an interrupted wait retain the observer for diagnosis or an explicit stop.
export async function completeRevision(directory, sha, options = {}) {
  const state = completionState(directory, sha, options);
  const now = options.now ?? Date.now;
  const remaining = state.handoff.deadline - now();
  const closed = state.expired() || remaining <= 0;
  if (closed) state.expire();
  let awaited = closed
    ? await revisionSnapshot(directory, sha, options)
    : ((await excludedCompletion(directory, sha, options)) ??
      (await awaitRevision(directory, sha, {
        ...options,
        deadlineMs: Math.min(
          options.deadlineMs ?? revisionWaitDeadlineMs,
          remaining,
        ),
      })));
  const handoff = state.handoff;
  if (now() >= handoff.deadline) state.expire();
  if (awaited.verdict !== "failure") {
    const sameSuccess =
      awaited.verdict === "success" && state.success(awaited.effectiveEvidence);
    if (state.expired() || now() >= handoff.deadline) {
      state.expire();
      if (!sameSuccess) awaited = completionExpired(awaited);
    } else if (awaited.verdict === "success") state.succeed(awaited);
  }
  if (!awaited.verdict) awaited = { ...awaited, handoff };
  if (awaited.unresolvedReason === "timeout") {
    const revision = readRevisionCoverage(directory).find(
      (record) => record.sha === awaited.requestedSha,
    );
    const pending = freshPendingRevision(revision, now());
    if (pending) {
      awaited = { ...awaited, unresolvedReason: "pending", pending };
    }
  }
  if (
    awaited.verdict === "failure" ||
    awaited.unresolvedReason === "wait_cancelled"
  )
    return { ...awaited, shutdown: { status: "retained" } };

  const unreadFailures = unreadActionableFailures(directory);
  if (unreadFailures.length > 0) {
    const receipt = {
      ...awaited,
      shutdown: { status: "retained", reason: "unread_actionable_failure" },
      unreadActionableFailures: unreadFailures,
    };
    if (awaited.unresolvedReason === "pending") state.pending(receipt);
    return receipt;
  }

  if (awaited.unresolvedReason === "pending") {
    const receipt = {
      ...awaited,
      shutdown: { status: "retained", reason: "pending_completion" },
    };
    state.pending(receipt);
    return receipt;
  }

  try {
    const terminal = await stopMailbox(directory, options);
    return {
      ...awaited,
      shutdown: shutdownConfirmed(directory, terminal, options),
    };
  } catch (error) {
    return {
      ...awaited,
      shutdown: {
        status: "unconfirmed",
        limitation: String(error).slice(0, 600),
      },
    };
  }
}
