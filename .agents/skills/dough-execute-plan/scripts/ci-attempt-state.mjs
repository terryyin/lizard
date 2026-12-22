// How one revision's listed attempts read as its exact CI state, shared by
// exact coverage (ci-mailbox-revision-coverage.mjs) and the source attempt
// behind an excluded revision (ci-excluded-revision.mjs).

// The preferred attempt among one revision's exact matches: a current
// success, then one still running, then the newest listed.
export function preferredAttempt(attempts) {
  return (
    attempts.find(
      ({ status, conclusion }) =>
        status === "completed" && conclusion === "success",
    ) ??
    attempts.find(({ status }) => status !== "completed") ??
    attempts[0]
  );
}

export function attemptState(attempt) {
  if (attempt.status !== "completed") return "pending";
  if (attempt.conclusion === "success") return "success";
  if (attempt.conclusion === "cancelled") return "incomplete";
  return "failure";
}
