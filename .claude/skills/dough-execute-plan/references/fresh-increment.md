# Guard a fresh execution increment or owned repair

## Publish

For a fresh increment or owned repair, use this after accepting semantic proof
and completing the independent refactor or recording its disposition. Keep the
recorded execution checkout, branch, ownership, and project hook contract.

Resolve the applicable requirements from this project's execution context. Put
their inputs in a temporary JSON file outside the commit's owned paths, and put
the intended commit message in a separate file. Invoke the installed command
directly from the execution checkout:

```sh
node '<installed-execute-plan>/scripts/execution-increment-delivery.mjs' fresh \
  --mode story-branch --workspace '<execution checkout>' --branch '<recorded branch>' \
  --authority publish --preparation-file '<requirements.json>' \
  --message-file '<commit-message.txt>' \
  --previously-published-base '<retained published base SHA>' \
  --target-ref 'refs/heads/<recorded branch>' --remote '<authorized remote>' \
  --repo '<owner/repo>' --host '<host>' \
  [--session-json '<json>'] [--coordinator '<value>' --observer-directory '<directory>']
```

Use `trunk` or `current-branch` when that is the established mode. Invoke from
the recorded branch. For `--authority publish`, supply the retained published
base, authorized target, repository, checkout and branch. Use the execution
branch in Story Branch Mode and the authorized trunk in Trunk Mode.
Caller-selected current-branch and supported host-owned work retain their
checkout and target.
A one-shot landing declares its existing `--tracking one-shot` contract; the
retained-result one-shot operation still owns that separate journey.

Without publication authority, use `--authority local-only` and omit publication
inputs. For current-branch work, retain the recorded checkout's HEAD before its
first commit as the base, including on an unpublished-base refusal.

Supply these fields in the preparation JSON:

| Field | Required input |
| --- | --- |
| `kind` | `planned` or `quick`, from the execution source. |
| `commit` | `agent` when [agent commits](agent-commits.md) applies; otherwise `git` for the ordinary Git contract, including caller-selected current-branch and one-shot work. |
| `generation` | Triggered generator operation, or an explicit `notRequired` reason when its trigger does not apply or compatible generation is already accepted. |
| `formatting` | This project's selective formatter operation, or an explicit `notRequired` reason when the project requires no formatting. Do not substitute hook-owned lint. |
| `summary` | Required project-summary mutation operation, or an explicit `notRequired` reason. Quick work must not invent an execution record. |
| `plan` | Required for planned work. Supply its workspace-relative `path` and positive integer `slice`. For ordinary completion, put owned plan evidence in the plan before invocation and list the plan in `ownedPaths` so delivery can mark the slice `done` and stage it. Quick work omits this field. |
| `progress` | Optional for planned work. Set `true` for an [owned CI repair](#publish-an-owned-ci-repair) or [progress awaiting hosted proof](#observe-progress-proof). Delivery checks obligations without marking the slice `done`. Omit for ordinary completion. |
| `staging` | `ownedPaths`: exact workspace-relative files whose entire working contents you own and want staged; `stagedPaths`: exact files whose already-staged changes you own and want committed without restaging their unstaged bytes. Supply both arrays, even when one is empty. |

An operation is an object such as
`{"command":["executable","argument"],"timeoutMs":120000}`. Resolve the actual
executable and each argument for the project. `timeoutMs` is an optional positive
bound for that process. An inapplicable operation is
`{"notRequired":"the concrete applicability reason"}`; it cannot also carry a
command. Supply the executable operation for each applicable requirement.

Each command runs directly with its argument array in the selected checkout,
without an implicit shell. If a compound project script is necessary, its
terminal result must reflect every required prerequisite's failure.

Resolve ambiguous staged ownership with its owner before invocation and
preserve their index entries. For separable changes in a shared file, stage
only your reviewed changes first and name that file in
`stagedPaths` only. Review the intended staged changes and project commands
under the existing delivery contract.

Use the same resolved commit contract for retries and keep project hooks
enabled. Resolve a refused agent identity under [agent commits](agent-commits.md).

For publication, follow the [candidate and proof rules](trunk-publication.md#publish-an-execution-increment-or-repair)
and supply the [observer owner inputs for the current host](trunk-publication.md#bind-observation).
Report any observation coverage gap alongside accepted publication.

A published success has `publication: accepted`, the original `commit.sha`,
and `receipt.sha`, the exact remote-accepted revision after any proof-governed
rewrite. Its observation is attached, reused, or an explicit coverage gap.
For progress that needs hosted evidence, [observe progress proof](#observe-progress-proof).
A local-only success has `report: committed-pending-publication`, `commit.sha`,
`publication: pending`, and `observation: null`, with no remote acceptance.

Once a fresh commit succeeds, retain its `commit` and returned `recovery`
(`candidateSha`, `suffixBase`, checkout/remote/target/host context) even if
delivery stops or throws. Each pre-push rewrite updates that pair. A
`delivery-interrupted` result keeps it and reports publication as unknown:
inspect remote acceptance through existing resume. A candidate-mismatch
retains the fresh receipt, never a later branch tip. A proof stop retains the
publisher's rewritten candidate/base; renew proof, then use existing-candidate
managed delivery with `validatedCandidate` (or interrupted-publication). Do
not rerun successful preparation or invent another commit to retry.

A thrown renewed-proof operation returns `validation-failed` with publication
stopped and its retained rewritten candidate/base. Renew proof before
existing-candidate delivery; that failure is not a push-only resume.

For a nonzero result, inspect its `operation` or commit `status`, error and
terminal details. Follow its printed `recovery` when provided. If no commit was
made, preserve the preparation edits and index, repair the named operation,
renew only invalidated proof, and repeat `fresh` with the same selected slice.
An already-committed or accepted candidate uses
[interrupted-publication recovery](trunk-publication.md#resume-an-interrupted-publication).

## Publish an owned CI repair

After accepting repair proof under the
[CI notification procedure](ci-monitor.md#handle-a-notification), use the
same `fresh` command with `kind: "planned"`, the real `plan.path` and repaired
`plan.slice`, and `progress: true`. This keeps obligation checks and leaves
slice status as recorded. Declare the repair files in `staging`. Leave the plan
out of both arrays when it is unchanged or holds only unrelated unstaged edits.
Include it in `ownedPaths` when the repair owns the entire working plan, or in
`stagedPaths` when the repair owns only the plan edits already staged. An
undeclared staged plan edit still refuses delivery.

Use the same observer and publication recovery. After acceptance, continue the
CI repair's restore and resume procedure. Apply the hosted-proof step below
when an interrupted slice still needs evidence of the repaired revision.

## Observe progress proof

After an accepted `progress: true` publication, when planned proof still needs
hosted evidence of that revision, run this read-only observation on the
attached observer before settling the slice:

```sh
node '<installed-execute-plan>/scripts/ci-mailbox.mjs' await-revision '<attached mailbox>' FULL_ACCEPTED_SHA
```

Use the exact target that observer already covers, the attached mailbox from
the delivery attachment, and `receipt.sha` after any rewrite. Inspect the
`CI_OBSERVER` receipt for the requested SHA, target, and exact attempt. Record
attributable proof in the plan. Settle open receiving obligations for that
evidence before ordinary guarded fresh without `progress`, which marks the
slice `done`. Leave the observer running: the same observer covers repairs,
later slices, and the
[completion operation](ci-completion-wait.md). Do not invent a direct provider
watch or use `complete-revision` here.

Failed, pending, unavailable, or mismatched evidence leaves the slice
`planned`. Owned failures use the existing
[repair path](ci-monitor.md#handle-a-notification); observe the accepted
repair SHA the same way before retrying ordinary done. A promise that names
a test execution at this published revision needs the receipt's exact
attempt. `effectiveEvidence.source: "inherited"` answers the revision's CI
status from the run it names and shows, in `requested.state: "undiscovered"`,
that nothing ran at this SHA, so that promise stays unfulfilled. A newer tip
cannot satisfy it either.

When the plan requires an Intent CI proof summary for that attempt, read it
with the
[retained CI proof reader](../../dough-test-optimization/references/evidence-and-leads.md#read-the-retained-ci-proof)
at the revision the mailbox names.

For a later records-only done delivery, CI may run no workflow for its
revision. Do not add an extra foreground watch solely for that done
paperwork. Keep `complete-revision` at the existing execution/review completion
boundary only. When hosted proof of the publication is optional or
observational, omit `progress` and use ordinary delivery; the observer still
handles delivered failures asynchronously.
