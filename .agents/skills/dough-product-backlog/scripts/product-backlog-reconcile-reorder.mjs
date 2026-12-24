// Applies one priority order, drafted against an earlier backlog, to the
// backlog published now. mergeBacklogs decides the combined order; only that
// order is taken from it, so every byte outside the queue entries stays as
// published. The publisher and the Dashboard share this, so it stays free of
// Node-only modules.
import { parseBacklog, queueHeading } from "./product-backlog-document.mjs";
import { mergeBacklogs } from "./product-backlog-merge.mjs";
import { reorderQueue } from "./product-backlog-place.mjs";
import { entriesIn } from "./product-backlog-placement.mjs";
import { BacklogError } from "./product-backlog-refusal.mjs";

// The drafted order and the published backlog cannot be combined. The message
// is the developer's sentence; the merge's own account is the cause.
export class ReorderConflict extends BacklogError {}

// Names at most two stories and counts the rest, so the sentence fits a phone.
function disputeSentence(titles) {
  if (titles.length === 0) {
    return "Your order could not be combined with the backlog on origin.";
  }
  const named = titles.slice(0, 2).map((title) => `“${title}”`);
  const rest = titles.length - named.length;
  const stories =
    rest > 0 ? `${named.join(", ")} and ${rest} more` : named.join(" and ");
  return `Your order and the one on origin disagree about ${stories}.`;
}

function reorderConflict(error, base) {
  // The draft lists the same stories as its base, under the same titles.
  const titles = new Map(
    parseBacklog(base).entries.map((entry) => [entry.identity, entry.title]),
  );
  const disputed = error.disputed.map((id) => titles.get(id) ?? id);
  return Object.assign(new ReorderConflict(disputeSentence(disputed)), {
    cause: error,
  });
}

/**
 * @param {string} base the backlog the order was drafted against
 * @param {readonly string[]} identities every queued story of the base, in the drafted order
 * @param {string} current the backlog published now
 * @returns {{source: string, changed: boolean}} the published backlog with the
 *   combined queue order, and whether that changed it
 * @throws {ReorderConflict} when the two orders leave a priority undecided
 * @throws {BacklogError} when the drafted order does not fit its own base
 */
export function reconcileReorder(base, identities, current) {
  const drafted = reorderQueue(base, identities);
  if (current === base) return drafted;

  let merged;
  try {
    merged = mergeBacklogs(base, drafted.source, current).source;
  } catch (error) {
    if (error instanceof BacklogError) throw reorderConflict(error, base);
    throw error;
  }
  return reorderQueue(
    current,
    entriesIn(parseBacklog(merged), queueHeading).map(
      (entry) => entry.identity,
    ),
  );
}
