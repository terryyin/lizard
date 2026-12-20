# Resolve consumers of a completed supplier

Use this shared procedure during completed selected work's landing or wrap-up,
or to explicitly correct an existing consumer agreement after supplier cleanup.
Refinement and planning remain possible while consumer execution is blocked.

## Which completed work takes the visit

Every completed selected work item with a recorded identity is a potential
supplier, including planless work [judged complete](#preserve-context-before-cleanup).
Pass the identity explicitly as `--supplier-identity` to Story Branch `integrate`
or Trunk `finish`, or as `supplierIdentity` to the Land APIs. Use the current
consumer visit even when the supplier branch has no known consumers. Skip the
visit for work without a recorded identity, such as a context-only or one-shot
instruction. Require proof of selected work's completion before satisfying
dependencies during a checkout landing or wrap-up.

## Preserve context before cleanup

Require the selected stable identity, canonical home, goal/outcome and proof,
its plan and status vocabulary when planned, a recoverable before-cleanup Git
revision, and authorized remote/integration target. All planned slices must be
done; planless work needs an evidenced outcome judgment from its instruction,
changes and results, including an evidenced no-change result. Never invent a
completion record because a supplier home is missing. Git history recovers
selected supplier evidence; it never invents live consumers.

Before deleting source or plan, commit the completed outcome and proof under the
calling workflow and retain its full revision and repository-relative paths.
Preserve that revision in accepted integration history. Recover with
`git show <revision>:<path>`; keep its anchor when the home is a story section.
The accepted integration SHA may differ from this revision and may no longer
contain those files. Preserve both facts honestly. If the evidence cannot be
preserved or recovered, leave the affected context intact and report the gap.

## Discover and judge each current consumer

<a id="visit-current-consumers-after-integration"></a>

Judge current consumers after accepted supplier integration. Use the supplier's
`visit` when supplied with the caller's accepted publication receipt.
Otherwise, or to revisit, run from the owned execution checkout:

```sh
node <installed>/dough-product-backlog/scripts/product-backlog.mjs visit-consumers --file <backlog> --supplier-identity <supplier identity> --accepted-revision <accepted supplier integration SHA> --remote <authorized remote> --target <integration branch>
```

On `status: "stopped"`, follow the reported `recovery`. Preserve local changes
and execution resources, and report the unfinished visit. On `status: "visited"`,
use `consumers` for current agreements and bases. Inspect `problems` and retain
affected work until discovery is complete. For a preliminary view of the
current checkout, use `discover-consumers --supplier-identity <supplier identity>`.
Use the accepted integration visit for resolution decisions.

For each consumer, read its canonical goal, scope, examples, recorded condition,
preparation and current plan. If required context is missing, retain the block
and report what must be recovered. Keep the observed dependency basis and the
story/plan content used for judgment. Condition satisfaction is agent judgment
with evidence, not text matching. Handle independently justified consumers
separately; one unresolved choice does not prevent another resolution.

Check the agreement against the
[supplier prerequisite boundary](../SKILL.md#record-a-necessary-blocking-dependency).
If it mixes a supplier prerequisite with the consumer's own implementation,
correct that agreement when the consumer's existing goal, scope and examples
settle the boundary, or the developer explicitly authorizes the correction.
Keep consuming the supplier outcome in the consumer's scope or acceptance
examples. Preserve the supplier identity, required outcome and recoverable
evidence; document why the removed clause is consumer work. A cleaned-up
supplier is recovered from that evidence, not recreated as a live story.
For a live supplier home, ordinary agreement authoring remains available.
After cleanup, use the explicit historical correction below only when the
revised supplier condition is fully proved. Keep the observed basis until that
guarded write; do not remove the wait by hand. Correction neither implements
nor completes the consumer, renews its readiness judgment, nor authorizes
execution.
If separating the responsibilities requires an unspecified product or
architectural choice, retain the agreement and name the actual decision for the
developer. If the supplier did not deliver the proposed prerequisite, retain
the agreement and name the missing behavior or evidence. Completion alone
proves neither that condition nor a choice of consumer scope.

Choose and verify the per-consumer outcome:

- **Directly satisfied:** the supplier outcome proves the condition without
  changing consumer assumptions. Cite the specific behavior and proof.
- **Bounded reconciliation:** the consumer's existing goal, scope and examples
  already determine the adjustment. Edit only affected story/plan assumptions;
  preserve their goals, slice status and preparation judgments. Verify the
  adjusted assumption against the delivered contract and existing intent,
  and record the changed paths, evidence and verification result. A moderate
  difference is one whose answer is settled by that intent, not a numeric score.
  Satisfy only when this verification proves the whole recorded condition.
- **Developer decision:** an unspecified behavior or architectural choice has
  multiple viable answers. Do not choose one. Keep `decision-needed` and put the
  actual question in `decision`; retain the competing behaviors, relevant goal/
  plan paths, supplier evidence and next developer action in the evidence summary.
  Cite any Accepted ADR conflict and stop that conflicting path for a human.
- **Still waiting:** the required supplier outcome is not delivered or its
  fulfillment cannot be verified. Record the missing supplier behavior or
  evidence and next action in the evidence summary. Consumer implementation
  still requires its own execution authorization; its absence does not keep a
  fulfilled supplier prerequisite blocked. Assumption edits alone never prove
  implemented supplier behavior.

For example, a completed endpoint returns retry intervals in seconds and rejects
legacy requests. A consumer already promising seconds can reconcile a stale
milliseconds plan assumption and verify the documented contract. A consumer
whose compatibility promise is unspecified needs “Which endpoint compatibility
behavior does the consumer promise?” If the condition also requires the
consumer's retry UI to be implemented, separate that UI work into the consumer's
scope and judge the corrected supplier condition against the endpoint proof.
A consumer requiring fractional-second intervals still waits if the supplier
only supports whole seconds.

Before writing, reread the consumer's goal, scope and plan and compare with the
context used above. Rejudge when intent changed, verification failed, or a
refusal identifies a changed agreement or basis. Supply the basis for the
agreement you actually reviewed.

<a id="apply-and-publish-a-direct-resolution"></a>

## Record and publish the evidenced outcome

After accepted delivery of the completed supplier on the authorized integration
target, copy the exact observed agreement into an input JSON object. Set
`state` to the judged `satisfied`, `decision-needed` or `waiting` outcome; remove
an obsolete `decision` or include the actual unresolved question. Add `resolution`:
`revision` is the full recoverable before-cleanup supplier SHA; `path` is its
repository-relative canonical home including the selected anchor; `summary`
explains the verification and fulfillment, or why the condition remains unresolved
and its next action. Evidence on a waiting/decision record never means satisfied.

```sh
node <installed>/dough-product-backlog/scripts/product-backlog.mjs resolve-dependency --file <backlog> --identity <consumer identity> --link <consumer home> --dependency-file <json path> --expect-dependencies <observed basis> --remote <authorized remote> --target <integration branch> --accepted-revision <accepted supplier SHA>
```

Supply `--plan <backlog-relative plan>` when the supplier's established plan is
absent from its recorded preparation. A plan-homed correction can use that home
as its plan. For evidenced planless completion, supply `--planless-complete
--completion-file <repository-relative proof path>` with proof readable at the
retained revision. Verify that the proof supports the supplier outcome.
Use `resolve-dependency` for an existing consumer agreement, including an
unresolved outcome after supplier cleanup. Keep the agreement as observed
for an ordinary resolution. Use `update-dependency` with live canonical homes
when authoring a new relationship.

For an evidenced agreement correction after cleanup, copy the observed record,
replace only the reviewed `implementation`, `rationale` or `condition`, and
append `--correct-agreement` to the command above. Keep the exact supplier
identity and `href`; this mode cannot introduce or retarget a relationship.
Require a `satisfied` judgment for the whole revised condition. In
`resolution.summary`, cite the delivered behavior and proof and explain why
each removed obligation belongs to the consumer's retained scope/examples or
the developer's explicit decision. Supply the recoverable supplier evidence and
accepted integration as above, including when the old record was already
satisfied. A flag, completed plan or readable proof file never establishes the
truth of the condition prose; the reviewing agent owns that judgment. If it
cannot make that judgment, leave the agreement unchanged and report the missing
evidence or human decision. Unresolved outcomes can still be recorded against
the unchanged agreement without this flag.

Follow the recovery in any refusal and reassess the current agreement before
retrying. After a write, reread the agreement, evidence, current basis and
`read-state` result. Preserve existing preparation judgments on resolution or
correction. Keep a changed-content indication after agreement, story or plan
edits. On repeat visits, retain the existing result and evidence whenever the
judgment still applies. Reassess preparation reasons only as directed below.

## Reassess a consumer's reasons after satisfaction

A dependency is not a
[readiness reason](record-preparation.md#assess-readiness-at-preparation-completion),
but a consumer assessed earlier may
carry a `not-ready` reason that only restates the condition just satisfied.
This is a separate assessment decision during the supplier's landing/wrap-up;
an explicit agreement correction alone leaves every preparation judgment and
reason as recorded and does not authorize this reassessment.
After `resolve-dependency` records `satisfied`, read the consumer's assessment
with `read-state --link <consumer home>` and reread each `not-ready` reason
against the story, its plan, and the satisfied condition. Judge each reason:

- A reason that states only the now-satisfied condition, such as "Waiting for
  the supplier's retry endpoint", is spent; leave it out.
- Every other reason stays, including one that mentions the supplier alongside
  another unresolved concern.

Decide by reading what each reason asks for, never by matching its text. When
any reason was spent, record a fresh assessment through the ordinary recorder
in [assessment commands](record-preparation.md#assessment-commands), keeping
the recorded refinement, approach, and plan: `ready` without reasons when none
remains, otherwise `not-ready` with exactly the remaining reasons. Use the
`basis.document` and `basis.plan` digests from `read-state`; a read taken
before resolving still matches. After a bounded
reconciliation, read after its edits and include the edited story and plan in
this judgment. A stale-basis refusal
means the consumer changed: read it again, rejudge, and record only that new
judgment. Leave an assessment with no spent reason, and a `ready` assessment,
as recorded. This reassessment changes no goal, scope, plan, or dependency,
grants no execution, and is part of the owned consumer changes below.

Publish owned consumer changes using the caller's authorized publication
workflow after accepted supplier integration. Until that publication, published
consumers remain blocked. When that publication incorporated other target
changes, run `visit-consumers` again with the same accepted supplier revision;
judge any consumer it adds and rejudge any agreement or relevant intent it shows
changed, then publish those outcomes the same way. Keep that workflow's ordinary
bounded retries: report persistent contention as an unfinished visit instead of
looping. This visit covers the integrated content it observed, not future
consumers. Finish this visit and publication, or explicitly retain unresolved
dependency work with its consumer agreements, evidence, discovery gaps and next
action in the existing active context, before the caller's final completion,
resource retirement or deletion of needed material. Do not create a reverse registry, a substitute
completion artifact, or claim unresolved relationships were satisfied. Report
per-consumer outcomes and reassessments, discovery gaps and retained context separately from
supplier publication and cleanup.
