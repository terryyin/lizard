---
name: lizard-process-pr
description: >-
  Process a Lizard pull request from product-backlog intake through evidence-based
  review, correction, performance qualification and an authorized disposition.
  Use for evaluating, accepting, correcting or processing incoming PRs, including
  batches, or for pre-closure qualification of a complete local issue repair.
  Preserve the requested review-only or delivery scope.
---

# Process a pull request

Make the PR backlog-owned first, then complete the requested scope with reusable,
revision-bound evidence. This is project guidance for Codex, Cursor and Claude Code.
It composes the installed Open Dough lifecycle rather than replacing it.

For `--local-change` or a handoff from `lizard-process-issue`, go directly to
[Qualify a local change](#qualify-a-local-change). The repair's existing owner
supplies scope and lifecycle; sections for hosted PR intake and delivery apply
only to actual PRs.

## 1. Put every PR in the product backlog first

Before substantive review, profiling, correction or merge:

1. Resolve the repository and PR URL/number; read `AGENTS.md`, `.agents/agent-map.md`
   and `.planning/PRODUCT-BACKLOG.md`. Minimal metadata lookup is intake work.
2. Search active stories and done records for that PR. Reuse its canonical owner
   when the requested work is already covered, including a Taken batch that names
   each PR. Do not create another item for each retry or review phase. A completed
   owner is history; genuinely new work needs a new linked identity.
3. For an uncovered PR, use [dough-product-backlog](../dough-product-backlog/SKILL.md):
   run its identity-evidence operation before allocating, write a canonical story
   with beneficiary, source PR, evaluable outcome, scope and key examples, then
   `add` it through the installed backlog script. Keep direction and unrelated order.
   The outcome may be a review decision; it need not promise to merge.
4. Confirm that the entry links to the canonical owner and that the owner explicitly
   names this PR. Only then continue. Missing backlog access blocks deeper processing.

Intake does not Take work or authorize external actions. Use the existing refinement,
planning and execution skills for the selected work. A review-only instruction
authorizes the review; record backlog ownership without turning it into correction
or delivery. Preserve existing authorization across resumes.

For an explicitly offline review that excludes commits/publication, keep the owner
queued, record the review decision in its canonical home and perform the authorized
analysis directly. Skip published execution admission, delivery and wrap-up. Report
the review result separately from pending backlog closure; the restriction does
not prevent the required local intake.

## 2. Load a compact evidence packet

Read the complete diff, discussion, inline threads, reviews, checks and dependency
claims once, in bounded sections. Keep raw data on disk and return paths, counts,
revisions and actionable details to the coordinator. Avoid printing tool catalogs,
whole transcripts or nested check-run metadata. Fetch individual patches as needed.

Prefer connected GitHub tools when available. On CLI hosts, the read-only helper
collects paginated REST evidence and review-thread states with `gh`:

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/pr_packet.py capture \
  --repo terryyin/lizard --pr 123 --out /absolute/evidence-directory
```

Use `inspect <packet-directory>` to verify and summarize a retained packet. `pack
--repo owner/name --input <json> --out <directory>` accepts an existing export;
see `--help` for its fields. The packet is a read snapshot, never merge clearance.
Refresh remote state/checks immediately before a dependent action. Head/base changes
invalidate affected conclusions even if a cached packet is intact.

Retain: owner identity, requested scope and existing publication authority; exact
head/base and frozen starting baseline; expected/actual behavior; shared consumers;
correction route and estimate; proof paths and applicability; next action/disposition.
Recover this small context on resume before searching raw history again.

### Keep evidence local

Write packets, benchmark output, logs and other raw proof only under the
checkout's Git-ignored `.planning/evidence/<pr-or-owner>/` or a path outside the
repository. Never stage or commit them, and write no `disposition.md`. The
lasting record is the story/plan proof summary Open Dough commits before cleanup,
the PR review or acknowledgement comment, commit messages and the final report.
Local paths in those records are working references, not durable evidence.
Keep local evidence while a later slice or resume still consumes it.

## 3. Decide what the contribution needs

### Check the near-future direction

Once the packet shows what the PR changes, apply the
[near-future direction check](references/direction-scope.md). Within the
direction, proceed automatically; beyond it or unclear, pause and ask the
developers for approval with the reason and a proceed/do-not-proceed
recommendation before any correction or delivery.

### Compare behavior and consumers

Reproduce on the current target through `analyze_file` or the CLI. Distinguish a real
defect from an obsolete example, already-fixed behavior, invalid fixture or a change
whose value does not justify its cost. A green contributor suite is evidence of its
assertions only. Check the reported example and a few discriminating nearby controls
against both target and proposal, including subsequent function boundaries/metrics.

Inspect the whole affected concept and its consumers, including other languages,
extensions, public names/counts, CLI output and the website when reached. Apply
[lizard-language-support](../lizard-language-support/SKILL.md) for reader work,
[dough-pfe](../dough-pfe/SKILL.md) for reuse decisions and
[dough-adr-awareness](../dough-adr-awareness/SKILL.md) for architectural constraints.
Prefer the existing semantic owner over parallel counters, per-token wrappers,
whole-stream buffering or PR-specific switches.

### Route hosted corrections

Before corrections, establish whether they can reach the contributor branch while
preserving history. Fork `push: false` alone does not disprove maintainer access;
combine `maintainer_can_modify` with a divergent, non-mutating dry-run when needed.
An up-to-date/no-op dry-run proves no write path. Do not force-push.

Estimate the complete correction and cleanup before editing. Preserve a current
story's time policy: the Fabio cohort defers correction above 15 minutes (review and
measurement excluded). That threshold is historical scope, not a universal timeout.
When work exceeds the selected bound, create/reuse a canonical correction with the
reproducer, expected result, remaining work and PR link; leave inadequate code
unmerged. Do not split a batch into review-only and deferred QA phases. Each owner
must reach a complete disposition for its named PRs.

## 4. Correct and qualify only the authorized scope

Use the selected execution workflow for corrections and independent post-change
refactoring. Review the aggregate change, including
untouched representations of the same concept. Preserve discriminating red/green
proof, valid controls and relevant shared consumers. Do not weaken an expectation
to disguise an implementation failure.

For runtime/per-token changes, read [performance](references/performance.md).
Freeze workloads before timing; measure affected API/consumers and broad CLI,
incremental and cumulative cost where applicable. Correctness comes before timing.
Keep heavy work serial. Nix shell entry mutates `.venv`: serialize **all** Nix
entries in one checkout, including reads and observer actions. Batch reads inside
one invocation; `PIP_QUIET=3` reduces noise without changing the required Nix wrapper.

Before accepting a corrected candidate, run full `nix develop -c python -m pytest`
and `nix develop -c make`, plus applicable hooks. Reuse proof only
when its promise, production bytes, inputs, interpreter/options and consuming
boundary still match. Evidence-only edits do not automatically require remeasurement.

## 5. Finish with an evidenced disposition

For authorized delivery, publish corrections without losing contributor history;
use the installed backlog Git adapters when combining backlog/done records. Verify
the final contributor head, base and tree against accepted proof, refresh required
checks, including current workflow/matrix/conditional-job applicability, and guard
the hosted merge with the exact head SHA. Stop if the head moves.
Local green checks never replace required hosted results. Do not merge while an
affected workload, refactor or required check remains unresolved.

Post comments/thanks only when authorized. After a confirmed merge, acknowledge
material corrections and retain one comment URL; check for an existing acknowledgement
before retrying. Close the owner through the normal wrap-up only when its scope is
complete. During wrap-up, delete the owner's local evidence directory unless
another active story still consumes it.

Report one of: review completed within requested scope; merged (with acknowledgement
state); unnecessary/already fixed with evidence; real defect deferred to a linked
correction; paused for developer approval beyond the near-future direction;
or blocked/pending with the precise unmet gate. A review, deferral or
closed PR is never labelled merged. A batch's final report accounts for every frozen
member; later arrivals require their own intake.

## Qualify a local change

Use the issue's existing story/execution or authorized unlisted one-shot as
owner. Accept the issue source, expected and actual behavior, starting baseline,
execution checkout, candidate revision or exact uncommitted tree, attributable
changes, and retained proof. This mode reviews and qualifies; it creates no
hosted PR, second backlog item, execution, or publication authority.

Read the **whole owned repair** as one diff, including its tests and refactors,
even if it spans several commits or has uncommitted files. Establish attribution
from the execution's proof and commit history; omit unrelated edits, trunk merges,
and workflow bookkeeping. Compare the final candidate with an equivalent
baseline without the repair, accounting for intervening trunk changes. Preserve
the original baseline for the reported reproduction. If a comparison cannot be
isolated safely, report what is missing and keep the dependent verdict pending.

Apply [behavior and consumer review](#compare-behavior-and-consumers) and
[qualification](#4-correct-and-qualify-only-the-authorized-scope) to this
aggregate candidate. Reuse the execution's independent refactor and
valid red/green proof. Evaluate performance for every repair: explain why it is
unaffected, or use [performance qualification](references/performance.md) for material
runtime effects on affected consumers and applicable CLI workloads. Apply the
story's bounds when specified; the runner's default is a screening result, not
a new project policy. Record consequential regressions and inconclusive evidence.

Return `qualified`, `needs correction`, or `pending evidence` to the execution
coordinator, with the owner, base/candidate, proof, performance result, and any
blocker. Use the existing conversation or plan proof records. A finding needing
correction returns to that owner; a changed candidate or integration base reopens
only affected proof. Leave CI, integration, and wrap-up with the existing workflow;
missing required qualification holds dependent delivery and closure.

The [experience summary](references/experience.md) explains the historical basis.
Read it when changing this skill or diagnosing a recurrence, not on every PR.
