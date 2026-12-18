# Completion attention

Apply this response judgment after the invoking workflow's applicable operations
settle. That workflow keeps ownership of its publication, review, CI/shutdown,
recovery, retirement, and dashboard reporting duties; sharing this judgment does
not acquire another workflow's operations or gates.

- On successful completion with nothing requiring attention, give no success
  message where the host permits it; otherwise use the minimum native response.
  Add no completion banner, recap, finding-ID list, recovery-SHA reminder, or
  acknowledgement task. Routine publication, successful refresh, default-checkout
  cleanup or refresh being not applicable, and verified retirement, including
  already-absent resources, require no attention message. A historical session
  path naming a retired checkout does not make its retirement incomplete.
  A direct landing with no CI observation obligation does not acquire one or
  report uncertain coverage solely from its absence.
- Recorded process findings, a valid follow-up queued under existing authority,
  and an explicitly authorized drop with recovery preserved require no reminder
  merely because those records exist. Their dispositions must be settled; an
  unresolved recommendation, adoption choice, missing correction input, draft
  awaiting keep/disposition, or other human-owned decision still requires attention.
  Settle a choice only with evidence and existing delegated authority; confidence
  that the choice is obvious cannot replace its human owner. Quiet completion grants no
  authority to start wrap-up or drop a finding; a follow-up starts on a
  developer's instruction or as the [named next story](#name-the-next-story).
- Use current dispositions: combine overlapping unresolved items once, retain them
  across unrelated successful checks, and omit an item only after an evidenced,
  authorized disposition settles it. A later green CI result does not dispose of
  an unresolved finding.
- Report a material concern, decision, action, failure, unfinished step, lost or uncertain
  CI coverage required by this invocation, deferred or stopped refresh, or blocked,
  partial, or unverified retirement. A requested process review that was
  unavailable or could not record or publish its findings also requires attention.
  An intentionally skipped optional review is not itself an exception. Begin an
  attention response with the prominent `DEVELOPER ATTENTION REQUIRED` phrase,
  before its actionable content. Give the useful facts, their consequence, and the next action, naming its
  responsible owner when known. Distinguish accepted publication from an
  unfinished later step so recovery repeats only unfinished work. Include a
  recovery location or revision when needed for that action; do not recap settled work.
- When retirement removed the checkout this session ran in, apply the same
  attention judgment; retirement alone adds no statement about where work landed
  or how to recover removed records. Any remaining attention names its fact,
  consequence, next action and owner for a new session or manual action. Ask no
  question, request no decision from this session, and give no command for it to
  run next. While the checkout survives, because
  retirement was held, a step remains unfinished, or the work is local-only, the
  response may still ask for the input needed to continue.
- When the developer explicitly requests details, provide the requested facts.
  Preserve an explicit review or retain stop and supply the information needed
  for that action; quiet completion never overrides it or supplies missing authority.
  Keep operational evidence in command results, available conversation context,
  and its existing lasting homes; silence and a marker never prove completion
  or relax publication, observation, shutdown, recovery, or retirement gates.

## Name the next story

With supplied dashboard launch context and a final `completed` report, name at
most one next story: the first in the backlog among this story's `ready` split
remainder and a retrospective follow-up queued under existing authority, when
nothing about it awaits a developer's decision. Name none while any decision
above remains open, for an `unfinished` outcome, or without dashboard launch
context. The dashboard checks queue membership, readiness, dependencies and the
trunk build itself, then starts that story with this launch's choices, holds it
with a reason, or leaves it for a manual start while automatic start is off.

Without supplied dashboard launch context, direct use makes no dashboard contact;
do not discover or invent a session to report to.

For Dough Land and Story Wrap Up with supplied dashboard launch context, apply
the shared [dashboard completion operation](dashboard-completion.md) after final
wording settles. Other callers retain their own reporting boundary; do not run
that closure operation for a retrospective or execution-complete handoff.
