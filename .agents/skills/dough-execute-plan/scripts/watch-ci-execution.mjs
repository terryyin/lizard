import { setTimeout as pause } from "node:timers/promises";
import { createCommandAcquisition } from "./ci-command-adapter.mjs";
import { InheritedSourceReadFailed } from "./ci-excluded-revision.mjs";
import { ciAttemptKey } from "./ci-failures.mjs";
import { createGitHubAcquisition } from "./ci-runs.mjs";
import {
  monitorUnavailableEvent,
  observationCause,
} from "./ci-monitor-unavailable.mjs";
import { createAcquisitionSuspension } from "./ci-observation-throttle.mjs";
import { readCiConfiguration } from "./ci-project-configuration.mjs";

export const executionBudgetMs = 8 * 60 * 60 * 1000;

// One execution, one incremental stream. Polling never calls an AI service.
export async function watchCiExecution({
  repo,
  branch,
  signal,
  gh,
  sleep = pause,
  emit = () => undefined,
  pollMs = 30_000,
  maxDurationMs = executionBudgetMs,
  now = Date.now,
  root = process.cwd(),
  observeCoverage = () => [],
  // A failed discovery withdraws locally observed progress as well as any
  // integrated-state and inherited evidence, including without a declared
  // policy.
  withdrawPollEvidence = () => undefined,
  registeredRevisions = async () => [],
  // Returns a signal that aborts once a revision is registered after this
  // call; a pending recheck pause then ends at once.
  armRegistrationWake = () => undefined,
  adapterTimeoutMs,
}) {
  if (typeof branch !== "string" || !branch.trim())
    throw new Error("Execution CI observation requires a branch");
  if (!(Number.isFinite(maxDurationMs) && maxDurationMs > 0))
    throw new Error(
      "Execution CI observation requires a finite positive budget",
    );

  const { adapter, workflow, integratedPolicy, pushExclusion } =
    readCiConfiguration(root);
  const observationAbort = new AbortController();
  const stopObservation = () => observationAbort.abort(signal?.reason);
  if (signal?.aborted) stopObservation();
  else signal?.addEventListener("abort", stopObservation, { once: true });
  const observationSignal = observationAbort.signal;
  const startedAt = now();
  const reportedIncomplete = new Set();
  // The acquisition's history and current-attempt reads, for coverage.
  const { acquireRuns, acquireFailure, ...coverageLookups } = adapter
    ? createCommandAcquisition({
        command: adapter,
        repo,
        branch,
        root,
        timeoutMs: adapterTimeoutMs,
        registeredRevisions,
        pushExclusion,
      })
    : createGitHubAcquisition({
        repo,
        branch,
        startedAt,
        workflow,
        gh,
        signal: observationSignal,
      });
  let consecutiveErrors = 0;
  // A failure whose diagnostic is still unavailable stays known across polls,
  // so losing observation by any path still delivers it before the loss.
  let knownFailureEvent;

  const reportObservationLoss = async (reason, cause) => {
    if (knownFailureEvent) await emit(knownFailureEvent);
    await emit(
      monitorUnavailableEvent({
        repo,
        branch,
        ...(adapter ? {} : { workflow }),
        reason,
        cause,
      }),
    );
  };

  const {
    held,
    clearReport: clearSuspensionReport,
    suspend: suspendAcquisition,
  } = createAcquisitionSuspension({
    emit,
    repo,
    branch,
    workflow,
    now,
    sleep,
    maxDurationMs,
    startedAt,
    observationSignal,
  });

  // Only the pause after a completed poll ends early on a registration;
  // retrying after a poll error keeps its full interval.
  const pauseUntilNextPoll = async (registration) => {
    try {
      await sleep(pollMs, undefined, {
        signal: registration
          ? AbortSignal.any([observationSignal, registration])
          : observationSignal,
      });
    } catch (error) {
      if (observationSignal.aborted || !registration?.aborted) throw error;
    }
  };

  try {
    while (now() - startedAt < maxDurationMs) {
      if (observationSignal.aborted) return;
      // Armed before the poll, so a registration landing during it still
      // brings one more check right after it.
      const registration = armRegistrationWake();
      let matching;
      try {
        matching = await acquireRuns(observationSignal);
      } catch (error) {
        if (held(error)) {
          await suspendAcquisition(error);
          continue;
        }
        // Ending observation lists nothing: it withdraws no recorded evidence.
        if (observationSignal.aborted) return;
        await withdrawPollEvidence(error);
        consecutiveErrors += 1;
        if (consecutiveErrors === 3) throw error;
        await sleep(pollMs, undefined, { signal: observationSignal });
        continue;
      }

      const registeredShas = (await registeredRevisions()).map((sha) =>
        String(sha).toLowerCase(),
      );
      const actionable =
        registeredShas.length === 0
          ? matching
          : matching.filter((run) =>
              registeredShas.includes(run.headSha?.toLowerCase()),
            );
      // Coverage's own events are emitted after any failure event. A failed
      // read of an inherited source is this poll's error, counted below.
      let coverageEvents = [];
      let pollError;
      try {
        coverageEvents = await observeCoverage(matching, now(), {
          ...coverageLookups,
          integratedPolicy,
          signal: observationSignal,
        });
      } catch (error) {
        if (error instanceof InheritedSourceReadFailed) pollError = error.cause;
        else if (!held(error)) throw error;
        else {
          await suspendAcquisition(error);
          continue;
        }
      }
      // A wait met while inspecting failures keeps what this poll already
      // learned: its coverage and incomplete records are still emitted below.
      let suspension;
      try {
        const { event, observationError, deferredFailureEvent } =
          await acquireFailure(actionable, observationSignal);
        if (event) await emit(event);
        knownFailureEvent = deferredFailureEvent;
        if (observationError) pollError ??= new Error(observationError);
        if (pollError) {
          consecutiveErrors += 1;
          if (consecutiveErrors === 3) throw pollError;
        } else {
          consecutiveErrors = 0;
        }
      } catch (error) {
        if (!held(error)) throw error;
        suspension = error;
      }
      for (const coverageEvent of coverageEvents) await emit(coverageEvent);
      const incomplete = actionable.find(
        (run) =>
          run.status === "completed" &&
          run.conclusion === "cancelled" &&
          !reportedIncomplete.has(ciAttemptKey(run.databaseId, run.attempt)),
      );
      if (incomplete) {
        await emit({
          type: "CI_INCOMPLETE",
          repo,
          sha: incomplete.headSha,
          branch: incomplete.headBranch,
          ...(adapter ? {} : { workflow }),
          runId: incomplete.databaseId,
          attempt: incomplete.attempt,
          conclusion: incomplete.conclusion,
          url: incomplete.url,
        });
        reportedIncomplete.add(
          ciAttemptKey(incomplete.databaseId, incomplete.attempt),
        );
      }
      if (suspension) {
        await suspendAcquisition(suspension);
        continue;
      }
      clearSuspensionReport();
      await pauseUntilNextPoll(registration);
    }
    await reportObservationLoss(
      `Execution observation budget expired after ${maxDurationMs} ms.`,
      observationCause.budgetExpired,
    );
  } catch (error) {
    if (observationSignal.aborted) return;
    await reportObservationLoss(
      error instanceof Error ? error.message : error,
      observationCause.observationError,
    );
  } finally {
    signal?.removeEventListener("abort", stopObservation);
    observationAbort.abort();
  }
}
