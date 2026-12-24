# Own executable proof

Map each applicable, checkable final-state promise from the plan's source and
current decisions to an owning slice and observable proof. Use inline links or
a compact table. A passing command must produce the promised observation.
Keep the map through refinement and resume. Before replacement slices are
ready, reassign the promises of the slices they replace, retain still-valid
proof, and align callers, fixtures, and assertions with the final success
and rejection behavior.

Apply [the test boundary rule](../../dough-post-change-refactor/references/refactor-checks.md#choose-the-test-boundary)
when choosing or accepting automated tests. For a new test or changed
boundary, check the layer, production entry point, and need for each
substitute. In a plan, name the typed inputs and collaborators for each
contract variant the unit cases exercise. If setup needs unrelated data or
services, [narrow the production contract](../../dough-post-change-refactor/references/refactor-checks.md#design-production-code-for-testability)
in the plan before accepting its proof design.

Inspect setup and assertions. Setup supplies preconditions. An outcome
supplied by setup is unproved. Retain independent observations. Completion
inside an operation leaves its caller's completion unproved.

Before editing or selecting proof, name the changed effect: the behavior,
output, default, or precondition that observers will meet differently,
including what is retired. Then
[choose proof from that effect](#choose-proof-from-the-changed-effect).
If many tests fail on an incidental effect, plan a
preceding Structure slice that narrows their assertions to their promises.
Apply the [failure policy](../../dough-execute-plan/references/failure-policy.md)
to every failure, including known pre-existing failures. Record that
attribution for diagnosis and preserve the failing assertion's promise.

For artifact preservation, use project-supplied identities and scope to name
the installation, physical store, and predecessor where applicable. Surface
target conflicts before dependent work, such as a Docker volume being proposed
for data held in a native installation. Match ordinary continuity proof to the
same store. A transfer needs migration authority and observed transfer proof,
and remains incomplete while deferred.

Obtain any required pre-change baseline before dispatching the change.
Reuse evidence with a known matching revision and relevant environment and
selection. If the original baseline is lost, label the reconstruction and
show comparable revisions and conditions before relying on it. A missing or
failed prerequisite stops its dependent work. Name the gap and continue
independent work.

| Situation | Proof |
| --- | --- |
| Existing untested behavior | Establish regression proof before changing it |
| Structure slice | Keep external behavior green |
| Interim behavior | Name the later slice that removes or replaces it |

Run focused checks at slice boundaries. Run every suite only when the project
workflow or user requires it. If asynchronous ownership changes, observe the
named lifecycle owner detecting background failure in time and cleaning up as
applicable after failure or shutdown. Use the lifecycle contract for timing.
An awaited exception alone proves neither obligation.

Obtain only missing observations within authority. If one is unavailable,
report the covered cases and the exact promise that remains incomplete. For
filtered runs, name observed variants and list unrun readers as unverified.
Give counts with the unit and matching retained observation.

## Choose proof from the changed effect

The plan names the affected behavior. The implementer chooses proof by what
the change does to its observers and returns the effect, the literal command
or steps, the inspected setup and assertion or signal, and the result. Before
dependent acceptance or publication the coordinator reuses that observation,
obtains the missing one, or returns the slice with the purpose, proof type,
and gap.

Each row selects the smallest suite that covers its effect. That suite is the
slice's focused check, and other suites stay with the project workflow.

| Changed effect | Proof |
| --- | --- |
| A default, visibility, shared layout, or input composition that changes what existing journeys already meet | Run the test directories whose journeys open that surface, including journeys that rely on the old behavior and never name the changed part, under the conditions that change, such as narrow or zoomed views. Count failures from each runner's summary. |
| Rendered output or a response field is added or changed | Search for whole readers by their form: whole-container counts, roles, focus or keyboard order, whole text, and whole-answer equality. Run those readers and the directory that mounts the surface. |
| A reading appears only under new state | Search for what produces that state. When only the change's own tests produce it, their proof stands. |
| A retired, renamed, or relocated message, status, label, value, declared name, module path, or call form | Search the whole project for the old text in the words observers use, including fixtures, stand-ins, and harness helpers. Run what reads it, including untouched tests. An assertion that the old text is absent now passes vacuously, so check what it was guarding. |
| A contract with callers at runtime, in another language, or in strings | Run the suite that owns the calling side as well as the changed side. |
| A signature, return type, or type changes, or typed or statically checked code imports a changed module | Search for importers of each changed module. Run the static check, check-only, on the changed modules and those importers, and the typecheck when a signature or type was edited. Unchanged importers can fail. |
| A file is added, removed or renamed, or a module now reaches a file it did not | Search the paths of its containing directories, ancestors included, and an unchanged sibling's path: an added file's name is not yet a term its consumers use. Keep matches that enumerate files (e.g. listings, globs, directory walks or fixed lists). Run the inventories, copy lists, identity or closure fixtures and whole-tree guards found. |
| A writer stops writing or moves state | Search for readers of that state by the name or pattern they read. For each reader, run or obtain a check that fails while the reader still depends on the stale state. |
| A test file moves, is renamed or retitled, or changes runner, engine, or lifecycle | Search the file's stem and titles across every test runner, shell test, and configuration that selects tests by name. Run each selector found and confirm that it selects tests. |
| A test case or guard is removed as covered elsewhere, or a retained case is credited with a path it has not been observed to protect | Observe the named survivor catch a fault on that path, as [prove a removal on the removed case's path](#prove-a-removal-on-the-removed-cases-path) says. |
| An operation becomes unconditional or needs a new resource, or a required input becomes optional | Run a caller, continuation, or recovery path that omits it. A fixture that supplies it leaves those callers unproved. |

Take search terms from the effect; changed paths are terms only when observers
refer to them. A change can have several effects, and each owes its row's
proof. Independent behavior, static, runtime, layout, and contract
obligations each need their own observation.

A search match, a passing count, a re-export, leaving it to CI, or a green
neighboring suite that never reads the effect leaves the gap open. If no
existing suite can observe the consequence, obtain a discriminating check
before acceptance: one that fails when the consequence is wrong or absent.
If the observation depends on an unresolved domain requirement, ask for it
and stop only the proof that depends on the answer.

Prior proof stands when its recorded observation names the boundary and the
change leaves that boundary as observed. Name it and why the boundary is
unchanged, with no new run or record. Equivalent purposes share one
sufficient proof.

### Prove a removal on the removed case's path

Do this for each test case or guard removed as covered elsewhere before
accepting its removal, and for a retained case before crediting it with a path
no recorded observation shows it protects:

1. From setup and assertions, name the arrangement that distinguishes the
   removed or claimed case, its expected outcome, and the survivor.
2. From a passing baseline, introduce one reversible product fault that makes
   the outcome go wrong for that arrangement alone. Confirm it takes effect
   there, for example by the removed case failing. If another guard still
   produces the outcome, fault the outcome itself and credit the survivor with
   protecting that outcome, not one particular guard.
3. Run the survivor's focused command. Its assertion on that outcome must fail
   because of the fault. Restore the product and observe the pass again.
4. Keep the arrangement, fault, named failing assertion and restored pass in
   the existing proof record.

For example, a removed case admits an exact pass under an unsupported policy,
and the survivor sets no policy. Refusing every exact pass fails the survivor
on its own path and proves nothing about the policy. Refuse only exact passes
with an unsupported policy. If the survivor stays green, keep the removed case.

A fault that changes no outcome, an unrelated failure, a matching title or a
missing run leaves the claim unproved. Name the missing observation and keep
the case or guard, restoring it if already removed, until a survivor is
observed catching the fault.

## Accept a repair on its affected behavior

Cover every failure the diagnosis names, including CI failures. Replay the
whole journey the cause reaches, including transitions before and after
the failing step, such as opening, operating, dismissing, focus return, and
navigation. Also prove the consumers of the repair's own changed effect.
Combine failures on one surface in one check. If the repair removes or
loosens the only assertion that distinguishes a promise, restore an
equivalent observation or report that promise incomplete.

## Plan and reuse developer-operated observation

Request developer action only when an open proof question requires a step
your tools cannot perform or an observation they cannot make. The probe
slice names each question, the rounds that answer it
(such as refusal and retry per supported browser), and the steps the developer
must do, such as authenticating locally or operating a native dialog.
Include all of them in the first request.

Judge baseline reuse by
[correspondence to the candidate and conditions](../../dough-execute-plan/references/live-action-regression-proof.md).
If text or another detail changes while the observed path stays the same,
reuse the baseline and prove the change with a regression check at the
emitted source. Cite both in acceptance. If the path changes what it consults
or does, such as checking a different permission or using a different sender
or click mechanism,
request one fresh observation for that path and reuse the rest. A promise
the baseline never observed remains unproved.

Use the plan's [retained-proof fields](planning.md#write-an-executable-plan)
for the native baseline. Record the promise, covered boundary, inspected setup
with revision and settings, observation locations, literal command or
developer steps, and result.

## Choose expensive proof before launch

Before long, repeated, or resource-intensive verification, assess the target
host using available evidence about workload, concurrency, duration or cost,
load, memory, and competing work. Name the host and conditions, and flag
missing, stale, or inaccessible observations.
Local measurements cover the local host. Evidence gathered after failure
informs the next attempt.

When refinement or slice planning finds a known proof condition that affects
when or where the story can run, such as a specific host, AC power, an
exclusive machine, or a load band, flag it in the story's scope. In the
affected slice's proof recipe, name the check, its required condition, and
how to tell whether the condition holds. The developer reads them there
before launch, chooses the timing and host, and owns changes to the proof
requirement. The condition is separate from preparation readiness, so a story
can be ready to take while the needed host is unavailable. Proof without such
a condition needs no note.

Apply the project's proof policy, including any thresholds or approval
requirements. Within existing authority, choose to run, reduce concurrency
while preserving coverage, sequence owned heavy work, or defer while
independent work continues. A healthy host with a credible workload can
proceed after a brief inspection. Coordinate owned work through existing
handoffs and pause/resume rules, including across worktrees on the same host.
Leave unrelated processes with their owners.

Record the host, workload, evidence and unknowns, decision, command and proof
owner, and reconsideration condition in the existing plan, handoff, or
conversation. Apply the [artifact survival check](../../dough-execute-plan/references/proof-evidence.md#preserve-decisive-artifacts).
For a deferral, name the outstanding observation, owner, next condition,
and next eligible action in the plan. When a recorded condition does not
hold at the check, defer that proof, keep any failure evidence and repair
obligation, and continue independent work. When only that check remains,
hand it back to the developer with the next eligible action.
The command owner follows a run through its terminal result.

Before repeating, reassess if failure, contention, workload changes, or stale
evidence invalidates the prior decision. Repeat an overloaded run only with
changed conditions or a supported basis. Use a bounded diagnostic retry to
test a stated explanation.

Keep required verdicts and accepted unchanged proof. A focused pass covers its
own boundary and leaves a failed required broad verdict open. A run outside
the required condition is retained for diagnosis and leaves the verdict
pending. Handle a failure or timeout within the condition, and independent
fixture and behavior defects, under the
[failure policy](../../dough-execute-plan/references/failure-policy.md).
A headroom decision leaves timeouts, coverage, scope, and authority with
their existing human owners. Report missing proof and keep the affected
promise incomplete.
