// Resolve the close's session before any push. Native evidence is a fallback
// only when the checkout has no competing Dashboard launches and the
// authorized target does not already hold the native session's record.
import { readFile } from "node:fs/promises";
import { readSessionEvidence } from "./execution-session-evidence.mjs";
import {
  git,
  observePublicationTarget,
  originTrackingRef,
} from "./publication-git.mjs";
import {
  resolvePublicationLandingContext,
  severalLaunchesOpen,
} from "./resolve-publication-landing-context.mjs";
import { sessionRecordPath } from "./sealed-session-record.mjs";
import { readSharedCheckoutNote } from "./read-shared-checkout-note.mjs";
import { hasSessionStory, isSessionId } from "./session-record.mjs";

function guardNativeSession(workspace, sessionId, backlogPath) {
  const path = sessionRecordPath(sessionId, backlogPath);
  return async ({ remoteTip }) => {
    if (!remoteTip) return undefined;
    const { stdout } = await git(
      workspace,
      "--literal-pathspecs",
      "ls-tree",
      "--name-only",
      remoteTip,
      "--",
      path,
    );
    if (stdout === "") return undefined;
    return {
      status: "session-identity-missing",
      fields: {
        error: `native evidence names session ${sessionId}, whose record is already published on the target`,
      },
    };
  };
}

async function nativeSession({ workspace, remote, targetRef }, backlogPath) {
  const kept = readSessionEvidence(workspace);
  if (!kept || kept.closedAt) return {};
  const { sessionId, story } = kept;
  const native = { sessionId, story, native: true };
  if (!isSessionId(sessionId)) return native;
  const nativeGuard = guardNativeSession(workspace, sessionId, backlogPath);
  const remoteTip = await observePublicationTarget(
    workspace,
    remote,
    originTrackingRef(targetRef, remote),
  ).catch((error) => {
    if (error.code === "transport-timeout")
      Object.assign(error, {
        stage: "fetch",
        remoteTip: null,
        pushIssued: false,
        pushCount: 0,
        classification: null,
      });
    throw error;
  });
  const stale = await nativeGuard({ remoteTip });
  return stale
    ? { refusal: { status: stale.status, ...stale.fields } }
    : { ...native, nativeGuard };
}

async function namedSession(retained, landingContext, checkout, backlogPath) {
  if (landingContext) {
    const launch = JSON.parse(await readFile(landingContext, "utf8"));
    return {
      sessionId: launch.reference,
      story: launch.identity,
      sharedCheckout: await readSharedCheckoutNote(landingContext),
    };
  }
  if (retained || (await severalLaunchesOpen(checkout))) return {};
  return nativeSession(checkout, backlogPath);
}

export async function closeTarget({
  session: { sessionId: retained, story },
  backlogPath,
  remote = "origin",
  ...request
}) {
  const checkout = { ...request, remote };
  const landingContext = await resolvePublicationLandingContext(checkout);
  const named = await namedSession(
    retained,
    landingContext,
    checkout,
    backlogPath,
  );
  const boundStory =
    landingContext === undefined ? (named.story ?? story) : named.story;
  const refusal =
    named.refusal ??
    identityRefusal(retained, named.sessionId) ??
    storyRefusal(story, named.story, boundStory);
  if (refusal) {
    return {
      refused: {
        work: { ok: false, ...refusal },
        record: { status: "not-published" },
      },
    };
  }
  const sessionId = named.sessionId ?? retained;
  // An invalid UUID throws here, before the work is pushed.
  sessionRecordPath(sessionId, backlogPath);
  return {
    sessionId,
    story: boundStory,
    native: named.native === true,
    nativeGuard: named.nativeGuard,
    landingContext,
    sharedCheckout: named.sharedCheckout,
  };
}

function identityRefusal(retained, named) {
  if (named && retained && named !== retained) {
    return {
      status: "session-identity-conflict",
      error: `retained session ${retained} differs from launch reference ${named}`,
    };
  }
  if (!named && !retained) {
    return {
      status: "session-identity-missing",
      error:
        "no landing context reference or retained session id names this session",
    };
  }
  return undefined;
}

function storyRefusal(retained, named, bound) {
  if (
    named &&
    retained !== undefined &&
    retained !== null &&
    named !== retained
  )
    return {
      status: "session-story-conflict",
      error: `retained story ${retained} differs from the session's story ${named}`,
    };
  if (!hasSessionStory(bound))
    return {
      status: "session-story-missing",
      error: "no story identity is bound to this session",
    };
  return undefined;
}
