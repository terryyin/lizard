# Await the applicable revision at completion

This reference owns when the single completion operation is required, how its
outcome affects those procedures, and the local command and receipt mechanics.
[CI observation and repair](ci-monitor.md) owns the observer, notification
handling, and the writer pause.

The coordinator owns one bounded completion operation whenever applicable CI
evidence is required: execution/review handoff, wrap-up closure on the authorized
target, and Story Branch trunk integration.
Use that target's observer and last accepted registered SHA; exclude newer tips,
other writers' revisions, unpublished candidates and other targets' green.
Local-only work and intermediate closure publications create no wait; report unavailable bridges.

When automatic retrospective is enabled, begin it as soon as implementation is
delivered, even with applicable CI pending. Supply observer, target, accepted SHA
and pending state. After review — or with `--skip-retro` or another explicit
review omission — publish the plan's [execution-complete record](finish-or-stop.md#record-execution-completion),
then invoke exactly one completion action. Wrap-up uses it after registering the
final accepted SHA: the closure or integrated SHA, or the last consumer
publication. Follow [completion mechanics](#completion-command-and-receipt-mechanics);
handle delivered failures at safe boundaries.

Success with confirmed shutdown ends observation; report `integrated_state` under
completion mechanics.
Another writer's failure creates no repair obligation. Success completes only once
every actionable failure delivered for this execution is repaired, proved infrastructure,
held by a reported active owner or explicitly excepted; no passing rerun or later green tip settles one.
Failure retains the observer and returns to [Handle a notification](ci-monitor.md#handle-a-notification);
never retries until green. Missing repair authority, ownership or a required
decision leaves incomplete work with failed revision and partial review preserved,
with no completion marker. An unresolved receipt establishes no success: report
its reason, effective evidence and shutdown. Pending or unconfirmed shutdown
retains resources; follow completion mechanics
for recovery or expiry. Observation cancellation is not execution or wrap-up cancellation.
Authorized repair uses publish/register and invalidates only affected review conclusions;
complete its new accepted revision at a later boundary. The retrospective gains
no repair, commit, push, backlog or observer authority.

## Completion command and receipt mechanics

Invoke the completion action with the exact retained mailbox and accepted
revision:

```sh
node '/ABSOLUTE/RESOLVED/SKILL/scripts/ci-mailbox.mjs' complete-revision '/EXACT/RECORDED/MAILBOX' FULL_ACCEPTED_SHA
```

When the observer ended before a receipt, follow
[managed completion recovery](#managed-completion-recovery).

On Codex, await the original command through the
[foreground wait](wait-for-proof.md#codex-foreground-waits). A silent command or
discovery-delay advisory calls for the same wait. Keep this action at the
completion boundary and await its combined receipt without assigning another
poller or running a separate stop, process poll, or terminal-report read.

Inspect the single `CI_OBSERVER` receipt. Retain its requested revision, target,
effective evidence, CI outcome, and `shutdown` evidence together; CI facts stay
distinct from shutdown facts:

- `verdict: "success"` with `shutdown.status: "confirmed"` satisfies completion
  observation and ends local observation.
- `effectiveEvidence.source: "integrated_state"` is that success under this
  project's declared [integrated-state policy](runtime-setup.md#select-ci): the
  accepted revision had no successful run of its own (`accepted` keeps its own
  state), and a successful current attempt at a later same-target snapshot
  that contains it (`validated`: SHA, run, attempt, URL, check, context and
  any required jobs; `ancestry`) validated the integrated state. Retain both
  revisions as evidence. When details are requested or needed for an action, say
  "<accepted SHA> published; integrated state validated at <validated SHA>",
  never that the accepted revision passed. This evidence requires no routine
  success recap. Keep the accepted SHA as the publication receipt for any
  closure, rebase or merge.
- `effectiveEvidence.source: "inherited"` answers for an accepted revision
  whose push the published workflow's push trigger excludes, so CI started no
  run for it. `inherited` is the current attempt at the revision that ran (SHA,
  check, event, run, attempt, URL, outcome), `exclusion` the excluded pushes
  between the two, and `requested` the accepted revision's own state, which
  stays `undiscovered`: no test ran at that SHA. The verdict is that attempt's.
  Report success as "<accepted SHA> published; CI skipped it, validated at
  <source SHA>", never that the accepted revision passed. A failure is the
  source's: with `inherited.registered: true` this execution published the
  source and repairs it through failure handling; with `false` another writer
  owns the repair, so report the failure with the source SHA and run. A `gap`
  with `unresolvedReason: "inherited_source_unavailable"` means the exclusion
  is proven and the source's current attempt ran on another target, under
  another check or as a changed run; report that gap.
- `verdict: "failure"` with `shutdown.status: "retained"` ends the wait without
  waiving the failure and keeps the observer available for diagnosis and
  authorized repair. Return to failure handling; do not claim completion or run
  a separate stop.
- On an unresolved receipt, report `effectiveEvidence.integrated.reason` and
  the relevant candidate reasons when they explain the missing validation.
- `unresolvedReason: "pending"` keeps the observer with
  `shutdown.status: "retained"`. Retain `pending`, `handoff.record`, its `pendingReceipt`,
  original `startedAt` and `deadline`, target/SHA and exact `handoff.command`.
  Repeat that command to resume the same owned observation and deadline. Use
  the retained handoff on `wait_cancelled` or after caller interruption.
  Defer wrap-up, cleanup and retirement while pending.
- `unresolvedReason: "completion_expired"` with detail
  `overall_completion_deadline` closes the unresolved handoff. Report expiry,
  shutdown and any cause in `observation`. Keep the closed handoff if green
  evidence arrives later. Handle a returned failure or unread actionable
  failure under the usual repair procedure.
- `effectiveEvidence.source: "exact"` with `revision.state: "undiscovered"` on
  an unresolved receipt means the requested SHA has no CI run of its own; it is
  no verdict. Report "no CI run at <SHA>" with the unresolved reason.
- Other `unresolvedReason` values are `timeout`, `observation_unavailable`,
  `wait_cancelled`, `incomplete`, `evidence_unreadable`, or
  `missing_registration`. Report the reason and use the receipt's `shutdown`
  evidence to decide whether the observer ended.
- `shutdown.status: "retained"` with `reason: "unread_actionable_failure"` keeps
  observation when unread `CI_FAILURE` evidence remains; that evidence is not
  acknowledged or erased by a later green revision.
- `shutdown.status: "unconfirmed"` returns the limitation and retains resources;
  do not treat unavailable shutdown as successful CI or as cleanup authority.

Progress: [`await-revision`](fresh-increment.md#observe-progress-proof)
(read-only). Keep `complete-revision` at completion. Explicit cancellation and
human-judgment stops still use the host adapter's stop command.

Return that complete receipt to the owning procedure. Do not interpret a
successful local command exit as a successful CI verdict.

## Managed completion recovery

When this coordinator's observer for the target has ended before the accepted
SHA has a completion receipt, run `execution-completion-recovery.mjs complete`
once. This also applies when a budget-expiry notice names that command.
Supply the same owner inputs as `resume` (`--workspace`, `--accepted-sha`,
`--target-ref`, `--repo`, `--host`, and the host session or Codex stream flags).
The command re-establishes this coordinator's observation of that SHA on its
authorized target and returns the ordinary `CI_OBSERVER` completion receipt
under [completion mechanics](#completion-command-and-receipt-mechanics).

On Codex, arm a fresh yielded stream for the same target and coordinator first
using the [Codex adapter](ci-notify-codex.md). Pass its `--coordinator` and
`--observer-directory` to the recovery command.
