// The execution mode a published plan decides under its Current decisions:
// "trunk", "story-branch", or undefined when it decides none. Only an
// affirmative decision counts ("This plan uses Trunk Mode", "Execution runs in
// Story Branch Mode", "Execute in Trunk Mode", or a decision led by
// "**Trunk Mode"); a rationale mentioning a mode, a quoted command example,
// or a mention elsewhere in the plan decides nothing. Two different decisions
// decide nothing either.
import { unfencedPlanLines } from "../../dough-product-backlog/scripts/product-backlog-plan-reader.mjs";
import { splitSource } from "../../dough-product-backlog/scripts/product-backlog-source.mjs";

const modes = { trunk: "trunk", "story branch": "story-branch" };
const affirmative = [
  /\b(?:uses?|runs? in|execute[sd]? in|starts? in)\s+(trunk|story branch) mode\b/gi,
  /^(?:[-*]\s+)?\*\*(trunk|story branch) mode\b/gim,
];

// The Current decisions section outside fenced code blocks, whose quoted
// lines are examples rather than the plan's own decisions.
function decisionsSection(text) {
  const { lines: raw } = splitSource(text);
  const unfenced = unfencedPlanLines(raw);
  const lines = raw.map((line, index) => (unfenced[index] ? line : ""));
  const start = lines.findIndex((line) =>
    /^#{2,}\s+current decisions\s*$/i.test(line),
  );
  if (start < 0) return "";
  const level = lines[start].match(/^#+/)[0].length;
  const end = lines.findIndex(
    (line, index) =>
      index > start && (line.match(/^(#+)\s/)?.[1].length ?? 99) <= level,
  );
  return lines.slice(start + 1, end < 0 ? undefined : end).join("\n");
}

/**
 * Every different mode the plan decides: none when it is silent, two when it
 * contradicts itself.
 * @param {string} plan
 * @returns {string[]}
 */
export function planModeDecisions(plan) {
  const section = decisionsSection(plan).replace(/`[^`\n]*`/g, "");
  const decided = new Set(
    affirmative.flatMap((pattern) =>
      [...section.matchAll(pattern)].map(
        (match) => modes[match[1].toLowerCase()],
      ),
    ),
  );
  return [...decided];
}

/** @param {string} plan */
export function planExecutionMode(plan) {
  const decided = planModeDecisions(plan);
  return decided.length === 1 ? decided[0] : undefined;
}

// The mode a new claim's plan decided, if any. A claim requested in the other
// mode is refused before anything is published; a `plan` request selects the
// decided mode instead of naming one.
export function requireDecidedMode(plan, requested) {
  const decided = planExecutionMode(plan);
  if (!decided || !requested || requested === "plan" || decided === requested)
    return decided;
  const error = new Error(
    `published plan decides ${decided} mode but the start requests ` +
      `${requested} mode; start in ${decided} mode, or revise and publish ` +
      `the plan's Current decisions`,
  );
  Object.assign(error, {
    fields: { decidedMode: decided, requestedMode: requested },
  });
  throw error;
}
