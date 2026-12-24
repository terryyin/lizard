// How a refused start words what holds it: the unsatisfied dependencies, the
// readiness assessment with the reasons it records, or a gap in the published
// facts.
import { blockedByDependencies } from "../../dough-product-backlog/scripts/product-backlog-story-dependencies.mjs";

// A preparation's assessment status followed by the reasons it records.
export function preparationStatus(status, reasons) {
  return reasons.length > 0 ? `${status}: ${reasons.join("; ")}` : status;
}

// An investigation's unselected approach is why its assessment blocks.
function describeBlocker(blocker, approach) {
  if (blocker.kind !== "assessment")
    return `published ${blocker.fact} ${blocker.fact === "dependencies" ? "are" : "is"} unavailable: ${blocker.problem}`;
  const unselected =
    approach?.kind === "unselected" ? "published approach is unselected; " : "";
  return `${unselected}published preparation is ${preparationStatus(blocker.status, blocker.reasons)}`;
}

// One refusal naming every blocker of a derived start eligibility: the
// unsatisfied dependencies together, then the assessment or a gap.
export function startRefusal({ blockers }, dependencies, approach) {
  return [
    ...(blockers.some((entry) => entry.kind === "dependency")
      ? [blockedByDependencies(dependencies.blocking)]
      : []),
    ...blockers
      .filter((entry) => entry.kind !== "dependency")
      .map((entry) => describeBlocker(entry, approach)),
  ].join("; and ");
}
