// The one projection of a revision's recorded coverage into its effective
// evidence and outcome, shared by the read-only wait, completion and the
// recorded verdict (ci-mailbox-await.mjs).
import {
  freshPendingRevision,
  revisionVerdicts,
} from "./ci-mailbox-revision-records.mjs";

// An exact state that proves no verdict ends the wait once cancelled, unless
// fresh progress explains pending work or the policy still permits
// integrated-state completion.
const endedIncomplete = (state, coverage, integrated, now) =>
  state === "incomplete" && !integrated && !freshPendingRevision(coverage, now);

// An excluded revision's effective status is its source attempt's: a terminal
// source settles it at once, a running one is followed, and a proven skip
// whose source answers as another target, check or run is an explained gap,
// never a wait for a run at the skipped revision.
function inheritedCoverage(coverage, revision, judged, now) {
  const { source, exclusion, gap } = coverage.inherited;
  const evidence = {
    source: "inherited",
    requested: revision,
    inherited: source,
    exclusion,
    ...(gap ? { gap } : {}),
    ...judged,
  };
  if (gap)
    return {
      evidence,
      outcome: {
        unresolvedReason: "inherited_source_unavailable",
        detail: gap.detail,
      },
    };
  if (revisionVerdicts.has(source.outcome))
    return { evidence, outcome: { verdict: source.outcome } };
  if (endedIncomplete(source.outcome, coverage, judged.integrated, now))
    return { evidence, outcome: { unresolvedReason: "incomplete" } };
  return { evidence };
}

export function effectiveCoverage(coverage, now) {
  if (!coverage)
    return {
      evidence: { source: "none" },
      outcome: { unresolvedReason: "missing_registration" },
    };
  const { integrated, inherited, ...revision } = coverage;
  // A validated descendant completes B while B retains its own exact state.
  if (integrated?.state === "success")
    return {
      evidence: {
        source: "integrated_state",
        accepted: revision,
        validated: integrated.validated,
        policy: integrated.policy,
        ancestry: integrated.ancestry,
      },
      outcome: { verdict: "success" },
    };
  const judged = integrated ? { integrated } : {};
  // An unresolved integrated judgement never hides a proven inheritance.
  if (inherited) return inheritedCoverage(coverage, revision, judged, now);
  const evidence = { source: "exact", revision, ...judged };
  const outcome = coverage.state;
  if (revisionVerdicts.has(outcome))
    return { evidence, outcome: { verdict: outcome } };
  if (endedIncomplete(outcome, coverage, integrated, now))
    return { evidence, outcome: { unresolvedReason: "incomplete" } };
  return { evidence };
}
