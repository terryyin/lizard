# DearDough Process Findings

Shared evidence lives in the linked Open Dough records. Project-owned findings and qualified practices keep their original identities here.

<a id="dd-404--absolute-sha-git-show-discriminators-fail-on-shallow-matrix-checkouts"></a>

- DD-404 retired after `dde1a337` replaced historical Git lookup with an in-repo fixture. [CI 42745089766](https://github.com/terryyin/lizard/actions/runs/42745089766) passed the shallow Ubuntu and Windows matrix on `a3ec770a`. Recover the SEED-052 occurrence at `7b7bb72d0d4edac878272201f9591bbb18e83a4a:DearDough.md#dd-404--absolute-sha-git-show-discriminators-fail-on-shallow-matrix-checkouts`.

Earlier local and shared compaction: `6cd0c9531a3428fc922d5a58b9b3e3299a01b16a`, `d1ffc74062ccf1e94dff1f45e96a4d1de07e1520` and `1fab8f40c7577f53b7736c79ea3f91b67a1fd0ca` (all `DearDough.md`). `7129516bc5bd9ba57f370a6353ffe0e10eb1c861` restored DD-010’s OCaml occurrence from DD-012.

<a id="dd-001--codex-stream-can-yield-before-exposing-observer-identity"></a>

## ODF-376 — Codex stream can yield before exposing observer identity

Former local code: DD-001. A delayed Codex stream can yield before publishing the CI observer identity. The later parsed identity was invisible to the coordinator. [ODF-376 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-376.md#odf-376)

<a id="dd-002--hosted-proof-slices-have-no-guarded-increment-that-stays-unfinished"></a>

## ODF-275 — Hosted-proof slices have no guarded increment that stays unfinished

Former local code: DD-002. Guarded publication used to require marking the slice done before the hosted proof could arrive. The coordinator used a manual commit and a later records-only transition. See DD-400 for successful later use of the guarded progress route. [ODF-275 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-275.md#odf-275)

## DD-004 — PR merge preceded a missing affected-workload performance gate

Apply the affected-workload gate before exact-head merge. For `SEED-010#review-fabio-malpezzi-prs` (Codex, execution time/release unknown, guidance baseline `2e21e404`), PR527 merged at `e871ae448` before the nested-function, async, match, continuation and class controls in `af27c910:.planning/slice-plans/004-fabio-malpezzi-pr-reviews/527-review.md` and plan obligation G1 were settled. The later 22 controls passed (upper 95% slowdown bound −0.6803%, `ad1f9aa1:docs/reviews/fabio-malpezzi-20261027/controls/`). The project's workload-selection gap preceded merge and remains a distinct, qualified finding.

## ODF-397 — Native Git bypassed the installed backlog merge adapter

Former local code: DD-005. Native Git bypassed the installed backlog merge adapter, including for apparently clean integrations. [ODF-397 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-397.md#odf-397)

## DD-006 — `python -c` import probes contaminate via argv0

Use a real script for checkout-isolated import probes. In `SEED-013#arrow-object-boundaries` (Cursor auto, 0.3.71, event time unknown), `lizard.py` resolved `abspath(sys.argv[0])` against cwd under `python -c`, causing false import-path failures. The harness's real `paired.py` workers were sound. See agent `89783fe2-57ff-41aa-b641-0cef9d98622b` and `ad1f9aa1:docs/reviews/fabio-malpezzi-20261027/pr531/corrected-slice3-prelaunch.txt` (2026-10-27T11:47:50Z).

## DD-008 — Fork `push:false` alone is not a contributor-route refusal

Combine `maintainer_can_modify` and a divergent-SHA dry-run push before rejecting a fork route. For `SEED-012#regex-literal-context` (2026-10-27T18:40:00+08:00, Cursor auto, 0.3.71 via `01afe9c`), PR528's fork said `push:false`, MCM was true and only the divergent dry-run proved access. No false delivery stop followed. See agent `7093d051-eac5-4592-b08e-cdb07e4ea249`, plan 008 slice 1.

## DD-009 — Plan-authorized contributor writes refused by host permission classifier

Plan-authorized PR533 fork publication and merge were blocked by the host classifier as “Create Public Surface” and “Merge Without Review.” `SEED-014#multiline-arrow-boundaries` (2026-10-27, time unknown, Claude Code Opus 5.5, 0.3.71 via `01afe9c`) required two conversation authorizations and stopped its CI observer. Plan 010 slice 4 at `3cdc283`, receipt `48eaccfb-ca45-4cd5-a7aa-dfecbbf15443`, push `1542385..b6074d8`, merge `a2d2ab7`. No correctness impact. Keep as a qualified host-policy observation.

## DD-010 — Coordinator base-versus-candidate ambiguity probes caught gaps green tests missed

Coordinator base/candidate probes found gaps that green parser tests missed. Keep directed opposite-role controls through semantic acceptance before expensive qualification.

- `SEED-014#multiline-arrow-boundaries` (2026-10-27, time unknown, Claude Code Opus 5.5, 0.3.71 via `01afe9c`): generic comma continuations and one-line object members prompted two return rounds and discriminating tests before `822bd05` (`3cdc283`, plan 010 slice 2; `testJavaScriptArrowBoundaries.py`).
- `SEED-024#resolve-issue524-label-types` (2026-11-02 UTC, time unknown, Codex, 0.3.80 at `a10a744`, 0.3.81 after `0e352b7`): contextual calls, operator handoff and export-default callbacks became regressions before merge (`61e23de`, plan 016 G14–G17; `7fac94f:test/test_languages/testTypeScriptAssertionRoles.py`). Final 490 cases preserved 200 earlier cases, with old timing retained only for its own bytes.
- `SEED-029#fsharp-support` (2026-11-04, time unknown, Claude Code Opus 5.5, 0.3.82 via `210ae36`): same-line attributes and `type A … and B` false function/missing member needed two discriminating test rounds before `65c552a`/`a20ab79`. Story clauses at `b0c42aa` covered the latter even without a literal example.
- `SEED-082#forgive-remaining-bodyless-shapes` (2026-12-01 +08:00, time unknown, Claude Code claude-opus-5-5, 0.3.117 via `3c2181eb`): slice 2 returned green with `begun=False` at three TypeScript hooks but no row distinguishing it from `begun=True`. The coordinator required a guard row (`TypeScript local interface and type alias`, red with `begun=True`, evidence `s2-pin-red.log`) before `8e1cebfc`. Slice 3's brief asked for the same control up front, and its guard row caught the plan's own default-call decision (`82b33ecc`).
- `SEED-082#forgive-bodyless-declarations` (2026-12-01+08:00, Claude Code Opus 5.5, 0.3.117; plan 054, first implementation commit `e309575b`): all key-example rows were green, but a retrospective probe of goal-level shapes still found the directive leaking past C++ `int read() override;`, a TypeScript interface method, TypeScript `declare function read(): number;` and Scala `def size: Int`, all pre-existing at base `4d49f0aa`. The plan's design premise was checked against the key-example rows only, although the Goal names "interface method". Correction story `SEED-082#forgive-remaining-bodyless-shapes`, plan 055.
- `SEED-029#ocaml-support` (2026-11-04, time unknown, same tool/release as F#): depth-zero `then`/`else`/`->` and literal one-line module examples corrected proof at `e8ecf8a`/`59ddc71` without product edits. The original depth-nested test also satisfied the bracket rule.
- `SEED-091#rust-pr-qualification` (2026-12-18T02:14:39.029000+00:00, Codex GPT-6, Open Dough release unknown, guidance at `d0b4863f`): both focused suites passed. Changing only whitespace in a Rust tuple access lost a token warning on #858 (`3993ad62`). Moving a local function into a loop added a false NS warning on #861 (`6145cf97`). Compiler-checked controls against master caught both before timing.
- `SEED-091#pr-729-receiver-recursion` (2026-12-22+08:00, time unknown, Claude Code claude-opus-5-6, 0.3.125; plan 078, first implementation commit `08baa3a7`): the plan's premise that the receiver token alone decides had been checked on the seed's examples and the existing tests only. Comparing master with the PR head on 167 Neovim files, before slice 2 was written, showed three Lua closures whose `self` belongs to the enclosing method. The plan was corrected first and no code was redone (`42a39f74`, `test_lua_self_in_a_closure_belongs_to_the_enclosing_method`).

## DD-012 — Absolute CLI corpus paths bind historical output hashes

Freeze literal CLI arguments and compare actual outputs before timing a relocated corpus. In `SEED-015#ternary-arrow-boundaries` (Codex, release unknown, guidance at `6f506711`, 2026-10-27 UTC/28 Singapore), the first EC2 freeze exited 1 before timing because the older hash embedded `seed015-optimized-8dac7b80/corpus`. Exact prefix correspondence explained the old bytes. Setup2 compared three actual identical outputs and retained failed setup/source hashes without weakening metrics. See `737aeaf` final-setup-failure/final-performance, G8, and later root-freeze/root-performance.

## ODF-264 — Unbounded discovery and CI payloads waste coordinator context

Former local code: DD-013. Project discovery and check-run payloads repeated unnecessary detail and forced narrower retrieval. The existing ignore rule already covers the website reports facet. [ODF-264 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-264.md#odf-264)

PR 569 also required narrower guidance and job reads. [Retained execution](https://github.com/terryyin/open-dough/blob/286c5e0dec58e72e9328b7dec4a1ab52e88710b1/docs/maintainer/findings/ODF-264.md#lizard--odf-264).

## DD-014 — Empty `gh pr checks` is not a green merge gate

In `SEED-010#review-lexical-js-prs` (2026-10-28T05:56:52Z, Cursor, 0.3.71), `gh pr checks --watch` returned no checks for `395ae04`. PR546 merged at `559b8c8` before the 14-job matrix appeared. Thanks followed green run 40640907400 (conversation `9e3d53de-1aaa-43d4-a4c0-161f4d937215`, segment_000, turns ~224–230). Lizard's own guidance already required the gate (`f0887ec`, §5). Later PR525/548 waited for all 32 exact-head checks on `b97f795` and `2416c37`. Keep the application lapse open.

## DD-015 — Interrupted Task recovery by inspecting uncommitted checkout

Interrupted Tasks left recoverable checkout evidence, which the coordinator inspected before resuming only unfinished work.

- `SEED-010#review-lexical-js-prs` (2026-10-28, time unknown, Cursor, 0.3.71): two interruptions left uncommitted product/evidence and no commits. Slice 2 ended in an evidenced non-merge (conversation `9e3d53de-1aaa-43d4-a4c0-161f4d937215`, segment_000).
- `SEED-019#template-interpolation-conditions` (2026-10-29T06:47:00+08:00, Cursor auto, 0.3.73): resumed the two outstanding attempt10 gates without retiming the other four, then merged PR545 (conversation `b6ecc26c-f7f1-4c5f-a3aa-2a2ccfa36047` L60).
- `SEED-021#dart-support` (2026-10-29T11:20:00+08:00, Cursor auto, 0.3.74): reviewed interrupted slice-6 refactor changes and tests, reran only the refactor, and delivered `7a5b0d7` (conversation `5ae6ce13-8910-4941-95bc-b0a708f808f0`).

## ODF-378 — First-landing expectation blocks story-branch increment publish

Former local code: DD-017. A first-trunk landing expectation incorrectly bound an intermediate story-branch delivery, causing a target mismatch before push. [ODF-378 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-378.md#odf-378)

## ODF-412 — Contributor publication carries spent qualification evidence

Former local code: DD-398. Publishing the entire execution branch put spent qualification evidence in the contributor review. PR548 selective staging was an execution-specific mitigation. [ODF-412 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-412.md#odf-412)

## ODF-367 — Source-only review restored formatter promises the plan proof narrowed

Former local code: DD-399. The plan named XML or CSV proof for a seven-formatter promise. Source review recovered XML, CSV, Checkstyle, HTML, clang, MSVS and extension-printer commitments before acceptance. [ODF-367 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-367.md#odf-367)

## DD-400 — Hosted CI-proof slices published with `progress: true` until observation

Guarded progress kept two Cursor executions unfinished until hosted proof was accepted, with ordinary done delivery and no manual agent-commit fallback. `SEED-035#publish-lizard-ci-proof` (0.3.86) retained three hosted receipts. `SEED-052#publish-explicit-ci-test-counts` (0.3.94) retained run `42745089766` and the Intent result after repairing the Windows and shallow-checkout failures. [ODF-275 evidence](https://github.com/terryyin/open-dough/blob/96e641815b9b7d957d97e03c612034d1c4093734/docs/maintainer/findings/ODF-275.md#odf-275). Full source rows: `09b475de260bd478059de2473c3898ed62a65eec:DearDough.md#dd-400--hosted-ci-proof-slices-published-with-progress-true-until-observation`.

## ODF-441 — Fresh-increment delivery retries stumble on Darwin mktemp suffixes and git-rm staging

Former local code: DD-401. Darwin mktemp requires trailing placeholders. Fresh-increment must put deletions already staged by git rm in stagedPaths. [ODF-441 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-441.md#odf-441)

## ODF-413 — Hosted-CI commitment marked observed before receipt or merge head

Former local code: DD-402. A merge-gated hosted commitment was marked observed before exact-head checks on the promised merged revision finished. [ODF-413 evidence](https://github.com/terryyin/open-dough/blob/483d3a1e8f0ea24b929675b9a195faca48ac8f47/docs/maintainer/findings/ODF-413.md#odf-413)

## DD-403 — Early cost-owner performance probe avoided unnecessary NS remediation

Probe cost ownership under quiet load before changing a product owner. For `SEED-035#ns-member-name-performance` at `43a07aafa2e1d7e28955ba554ced3263baca1874` (2026-11-06T21:25:18+07:00, Cursor auto, 0.3.86), attempt5 cumulative API parameters failed at ~+4.51% upper. On the refreshed target the prior set (~+0.98%) and full candidate (~+1.41%) passed, so the as-authored `_member_name` landed with six gates under 3% and no NS remediation. See `ad1f9aa1:docs/reviews/fabio-malpezzi-SEED-034/pr554/seed035-slice1/` and `seed035-slice2/`.

<a id="dd-405--windows-ci-proof-tsv-newlines-needed-successive-write-boundary-repairs"></a>

## ODF-488 — Windows CI-proof TSV newlines needed successive write-boundary repairs

Former local code: DD-405. Lizard's Windows pipeline tests passed after `a6fa1479`, `e22e93c4` and `a3ec770a` normalized captured stdout and forced LF at the converter and helper write boundaries. [CI run 42745089766](https://github.com/terryyin/lizard/actions/runs/42745089766) verified the local repair on `a3ec770a`. The shared TSV contract remains open. [ODF-488 evidence](https://github.com/terryyin/open-dough/blob/96e641815b9b7d957d97e03c612034d1c4093734/docs/maintainer/findings/ODF-488.md#odf-488).

## ODF-482 — Source freshness can select a contributor merge base without the claim

<a id="dd-489--source-freshness-can-select-a-contributor-merge-base-without-the-claim"></a>

Former local code: DD-489. After PR 569’s guarded merge, one of two best bases lacked the claim. Integrating the accepted target restored the normal check. [Retained evidence](https://github.com/terryyin/open-dough/blob/286c5e0dec58e72e9328b7dec4a1ab52e88710b1/docs/maintainer/findings/ODF-482.md#lizard--dd-489).

## DD-490 — Planned proof home was already oversized without a reorganization decision

When slice planning names an already-oversized suite as the only proof home and supplies no extract seam or size exception, post-change refactor correctly stops on the file-size gate and delivery waits on a human reorganization choice. Prefer naming the cohesive extract (or an authorized exception) in the plan before execution when the suite is known to exceed 250 lines.

### Occurrences
- Execution: SEED-067#cognitive-comma-ends-ternary
  - Timestamp: 2026-11-20T23:13:00+08:00
  - Tool: Cursor
  - Open Dough release: 0.3.109
  - Evidence: plan 034 outside-in proof named `testCognitiveComplexity.py` (~1377 lines); conversation `708d604e-26b6-4ae7-94ff-9212fda6318d` refactor stop then human chose option 1; delivered extract `test/test_extensions/testCognitivePeerCommaEndsTernary.py` at `579fd508`
  - Observed effect: Slice 1 product/proof were accepted before commit; delivery paused until extract authorization; extract completed and increment published
  - Inference: The Jidoka stop matched the file-size rule; avoidable cost was the mid-delivery human decision that planning could have pre-settled
- Execution: SEED-075#ruby-percent-literal-context. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-516.md#evidence-2026-11-30-lizard-dd-490). Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.
- Execution: SEED-075#perl-word-operator-context. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-516.md#evidence-2026-11-30-lizard-dd-490). Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.
- Execution: SEED-075#kotlin-adjacent-nested-comments at `09437ff0`. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-516.md#evidence-2026-11-30-lizard-dd-490). Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.
- Execution: SEED-097#ruby-inline-modifier-before-end at `d255622d`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 081 at `102e0fea` put a test in `testLua.py` (505 lines, unmentioned) and all Ruby tests in `testRubyBlockEnds.py` (210 lines before about 70 more); session `75a95a41-6b74-4e90-acc2-e9c94b28b495`, refactor stop on 2026-12-22 between 18:33 and 18:39 +08:00; new files `testRubyModifierEnds.py` and `testLuaModifierEnds.py` at `d255622d`
  - Observed effect: The refactor pass split the Ruby file and stopped on `testLua.py`. The coordinator moved the new test to its own file, reran `make` and resumed the reviewer. No human decision was needed.
- Execution: SEED-091#pr-750-scala-interpolation at `d8482e04`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 078 at `dd920476` settled the 1457-line `testScala.py` but not `lizard_languages/scala.py` (359 lines on master, 470 after the merge); refactor stop on 2026-12-24 between 14:41 and 14:51 +08:00; `scala_tokens.py` and `scala_states.py` at `d8482e04`
  - Observed effect: The refactor pass stopped once. The coordinator wrote the split into the plan and resumed the same agent. Sibling plan 082, prepared for the same file, had settled its split. No human decision was needed.

- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`
  - Timestamp: 2026-12-22T21:30:09+08:00
  - Tool: Claude Code
  - Model: claude-fable-5-2
  - Open Dough release: 0.3.125
  - Evidence: commit `59ce6428`; plan 080 at `314c2270`, slice 7, history of the December 22 timing.
  - Observed effect: After the timing gate failed, the coordinator applied the optimization the plan named to the reader hook itself, in a background session, and later ran both 24-launch timing series itself. Slices 1 to 3 and the merge slice went to implementation agents.
  - Inference: The edit was a set lookup the plan had already described, and a fresh agent would have needed the timing context. The guidance does not say whether a repair inside a measuring slice needs delegation.

## DD-491 — Black assumed as selective formatter, then `git checkout` wiped the slice

Lizard’s delivery path is check-only `pycodestyle` via `make`/hooks, not an autoformatter. Invoking Black as “selective formatting” rewrote single-quote style (including import-only touchpoints); undoing with `git checkout HEAD --` on tracked paths erased the uncommitted Behavior change and forced a recovery re-apply plus focused re-proof before publish.

### Occurrences
- Execution: SEED-068#js-asi-parenthesized-assignment
  - Timestamp: 2026-11-21T00:07:10+08:00
  - Tool: Cursor
  - Model: auto
  - Open Dough release: 0.3.109
  - Evidence: coordinator transcript `51d6175b-e986-46af-bcfe-b3c4b397fcd5` (Black on owned paths → checkout wipe → recovery Task); `open-dough/evidence/recovery-note.txt`; `recovery-focused-proof` (1331 passed); plan Current decisions now record check-only pycodestyle / do not run Black; increment `3dd86338` used `formatting.notRequired`
  - Observed effect: Tracked slice edits wiped after Black; recovery restored seam and proof; delivery completed without autoformat
  - Inference: Resolve this project’s selective-format identity before naming a tool; do not use destructive checkout to reverse formatter noise on uncommitted owned work

## ODF-550 — Coordinator implemented a planned slice instead of delegating it

<a id="dd-492"></a>
<a id="dd-492--coordinator-implemented-a-planned-slice-instead-of-delegating-it"></a>
Former local code: DD-492.

- Execution: SEED-075#ruby-percent-literal-context

[Account and evidence at ODF-550](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-550.md#evidence-2026-11-30-lizard-dd-492).
Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.

- Execution: SEED-097#ruby-inline-modifier-before-end at `d255622d`
  - Timestamp: 2026-12-22T18:29:43+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: session `75a95a41-6b74-4e90-acc2-e9c94b28b495`; run records `red.log` and `green.log`; delegation guidance allows local work "only for a single interactive slice"
  - Observed effect: The coordinator implemented the plan's one slice itself, in 2.9 active minutes, in a background session where no developer took part. A separate agent did the refactor pass.
  - Inference: Whether a one-slice plan in a background session counts as interactive is unclear in the guidance.

## DD-493 — Absolute one-second Svelte timing assertions fail `make` under host load

Other. `testSvelte.py`'s linear-time tests assert under 1 s of wall-clock time. Under coverage at load average ~29, six to seven of them failed (1.4–2.8 s) in two `make` runs. They passed alone (92 in 2.4 s), and the full suite without coverage passed.

### Occurrences
- Execution: SEED-075#ruby-percent-literal-context
  - Timestamp: 2026-11-26T07:03:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.114
  - Evidence: coordinator session `e5ddabd7`: `make` failed twice with Svelte `AssertionError: 1.42… not less than 1`; `uptime` load 29.22; `python -m pytest`: 3732 passed
  - Observed effect: about 3 minutes of reruns and diagnosis; the full `make` gate stayed red locally for reasons unrelated to the change
  - Inference: concurrent worktree sessions sharing the machine make absolute wall-clock bounds unreliable as a local gate

## ODF-552 — `nix develop -c` from `AGENTS.md` fails on this host without flake features

<a id="dd-494"></a>
<a id="dd-494--nix-develop--c-from-agentsmd-fails-on-this-host-without-flake-features"></a>
Former local code: DD-494.

- Execution: SEED-075#plsql-national-literals
- Execution: SEED-075#plsql-nonstrict-case
- Execution: SEED-078#c-family-pr-timing
- Execution: SEED-078#nd-without-logical-operators

[Account and evidence at ODF-552](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-552.md#evidence-2026-11-30-lizard-dd-494).
Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.

## ODF-555 — Coordinator acceptance and paired timing caught two defects after green implementer proof

<a id="dd-495"></a>
<a id="dd-495--coordinator-acceptance-and-paired-timing-caught-two-defects-after-green-implementer-proof"></a>
Former local code: DD-495.

- Execution: SEED-075#plsql-nonstrict-case

[Account and evidence at ODF-555](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-555.md#evidence-2026-11-30-lizard-dd-495).
Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.

## ODF-556 — An evidence subheading blocked guarded delivery

<a id="dd-496"></a>
<a id="dd-496--an-evidence-subheading-blocked-guarded-delivery"></a>
Former local code: DD-496.

- Execution: SEED-078#multiline-token-long-names

[Account and evidence at ODF-556](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-556.md#evidence-2026-11-30-lizard-dd-496).
Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.

## ODF-557 — Default paired timing on the shared host could not settle a 3% gate

<a id="dd-497"></a>
<a id="dd-497--default-paired-timing-on-the-shared-host-could-not-settle-a-3-gate"></a>
Former local code: DD-497.

- Execution: SEED-078#c-family-pr-timing

[Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-557.md#evidence-2026-11-30-lizard-dd-497).
Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.

- Executions: SEED-091#scala-pr-qualification, SEED-090#c-family-brace-counter, SEED-094#and-before-assignment, SEED-091#merged-batch-performance, SEED-091#pr-batch-performance-qualification, SEED-094#qualify-parser-prs, SEED-091#pr-858-rust-tuple-fields. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/81b798e0ad72af42d5b12ece7eb64c998c2f4a74/docs/maintainer/findings/ODF-557.md#evidence-2026-12-21-lizard-odf-557). Source recovery: `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`.

- Execution: SEED-091#pr-811-escaped-members at `d3c5435b`
  - Timestamp: 2026-12-22T01:03:07+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.125
  - Evidence: Plan 074 at this log's revision, slice 2 result; PR #811, merged as `18e672c4`.
  - Observed effect: The series was queued by about 21:00 and started at 01:03, after the series of #745 and #752. It then gave its 24 valid launches in about an hour, with one replaced for host load.
  - Observed effect: While it waited, four sibling PRs merged. One of them changed the JavaScript and TypeScript reader, so the full suite, `make` and the examples had to run again on a new merge. The timing was kept, because the measured edits were unchanged.
  - Observed effect: Two sessions held different views of the queue order, and messages had to correct them.
  - Inference: A long queue also ages the baseline, not only the verdict.

- Execution: SEED-091#pr-838-escaped-generic at `0f2c3a06`
  - Timestamp: 2026-12-22T02:04:55+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.125
  - Evidence: Plan 076 at `4a2f5b97`, both slice results; PR #838, merged as `ad8e3b02`.
  - Observed effect: The series waited more than three hours behind four others. All four PRs merged meanwhile. The 24 launches passed, but on the new merge one of the PR's own tests failed, because PR #811 had changed a shared rule. The correction needed a second series of 24 launches.
  - Observed effect: The hosted checks still showed the PR as clean, because they had run against the older master.
  - Inference: Running the focused tests on a fresh merge just before the first launch would have saved the first series.

- Execution: SEED-091#pr-703-rust-braced-return-types at `7708c1c7`
  - Timestamp: 2026-12-20T10:36:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.120
  - Evidence: Plan 067 at `af54a090`, slice 1 result; PR #703, merged as `742333ff`.
  - Observed effect: The verdict took about 14 hours. Five sets were stopped: one overlapped another benchmark, one had a driver fault, one met general load, one was stuck on its CLI comparison when master moved, and one ended when #858 merged and changed the same file. The final set needed 185 launches to keep 84. Another session's benchmark spoiled 27 and host load 66. After the two sessions agreed turns, the remaining 68 launches finished in about three hours.
  - Observed effect: A filter on process names missed test suites from other projects, and a first launch passed it with an interval 27 points wide. Starting only at 80% idle CPU and replacing a launch on two samples below 70% kept the final set usable. Setting the CLI comparison to 4 seconds instead of the default made each launch so long that it was disturbed eight times running.
  - Inference: A shared runner that checks idle CPU and holds one lock per host would have avoided most of this. Each session wrote its own driver.

- Execution: SEED-091#pr-667-csharp-interpolation at `566b1598`
  - Timestamp: 2026-12-20T12:58:36+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.124
  - Evidence: Plan 070 at this log's revision, slice 1 result; PR #667, merged as `f918761c`.
  - Observed effect: The shared Mac gave 47 of 48 valid launches in about eight hours, with 31 attempts replaced for host load. On an idle cloud machine all 48 were valid the first time, in under two hours.
  - Observed effect: An agent started with remote isolation ran on the same Mac without an error, as in #858. Its own host check caught it. A one-time cloud scheduled task gave a real cloud machine.
  - Observed effect: The hosts disagreed on one comparison: -1.65% to +0.00% on the Mac with Python 3.9, and +0.93% to +3.47% in the cloud with Python 3.13. The developer accepted that cost.
  - Inference: The gate names no interpreter or machine, so its verdict can depend on which host was free.

- Execution: SEED-091#pr-745-template-owner at `cfb07b47`
  - Timestamp: 2026-12-21T18:10:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.125
  - Evidence: Plan 075 at `a948b535`, slice 1 result; PR #745, merged as `cfb07b47`.
  - Observed effect: The series was ready at 18:20 and waited until 20:46 for another session's. It was also queued behind a third session, which ended without timing or leaving a signal, so the driver would have kept waiting for a file that never came. Once started, it gave its 36 valid launches in 103 minutes with one replaced for host load.
  - Observed effect: The plan expected launches of one to two minutes, but one pass over its corpus took 18 seconds, which means about 15 minutes a launch. Taking every 8th file before any timing gave launches of 64 to 142 seconds. Nobody had timed a pass while planning.
  - Inference: A lock that is released when its session ends would have avoided the stale wait. Timing one pass when the corpus is chosen would have caught the wrong size.

- Execution: SEED-091#pr-861-rust-local-functions at `0863e6f7`
  - Timestamp: 2026-12-21T17:33:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.125
  - Evidence: Plan 071 at `ac5dc53e`, slice 4 result; PR #861, merged as `8ee9cab4`.
  - Observed effect: The fix was committed at 17:43 and qualified at 23:38. Its 24 valid launches took 67 minutes, with three replaced for host load. The rest was mostly waiting for other sessions' series.
  - Observed effect: This session agreed by message to time after #822 but left no waiting process or marker. #822 ended at 20:45. The next session saw no process, took this one as ended and started at 20:47, so the slot was lost for 1 hour 44 minutes. A queued driver that always writes an end marker then held the next slot.
  - Observed effect: This session's single screening run overlapped the first launch of #822's series, which was dropped and restarted.
  - Inference: A message does not hold a slot once its session is idle. A queued process or a lock per host does.

- Execution: SEED-091#pr-800-ts-call-type-arguments
  - Timestamp: unknown
  - Tool: Cursor
  - Model: grok-4.7
  - Open Dough release: 0.3.125
  - Evidence: Plan 061 remeasure learning; qualification note for master `b8ce0c6a` and candidate `6f6e6e33`; archived stale comparisons `stale-6324bcab-226b23a4/`, `stale-3c01feae-7e117450/` and invalid `inconclusive-short-batches` launches. Event dates 2026-12-22 to 2026-12-23.
  - Observed effect: Slice 7 intervals became stale after later reader repairs and later trunk production changes. Several 12-launch comparisons were archived and restarted. Host load produced invalid short-batch launches and competing-load replacements. The final quiet series settled `api` inside 3% and left `api-parameters` and cognitive as confirmed slowdowns. Qualification was not claimed. PR #800 stayed open.
  - Inference: A shared host still cannot keep a 12-launch paired series quiet while trunk production keeps moving. Each session still writes its own driver, load check and replacement rule.

- Execution: SEED-091#pr-733-statement-breaks at `fe51754e`
  - Timestamp: 2026-12-24T14:50:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 082 at `efe3f512`, slices 3 and 4; merge `749d43c7`.
  - Observed effect: The first of 60 launches waited 61 minutes for other sessions' benchmarks. While the series waited and ran, until 18:17, #750 landed with its own Scala counter. The code had to be combined and Scala timed again with 24 launches in 28 minutes. Four of 88 launches were replaced for a recorded benchmark or load.
  - Inference: Source freshness was checked before the series was queued, not when it could start. #750 was already Taken, so timing Scala last would have saved the first 24 Scala launches.

- Execution: SEED-091#pr-845-modified-ccn at `afca855e`
  - Timestamp: 2026-12-24T14:29:08+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 077 at `56f969a6`, slice 6.
  - Observed effect: The 60 launches ran from about 14:30 to 17:37. The start check gave up after 10 minutes and launched on a busy host, so sibling sessions' work reached 14 of them. The replacements needed until about 19:10, and one of them overlapped again. #733 and #750 landed meanwhile, so the code had to be combined and checked again.
  - Observed effect: One replaced launch had started over the load limit. The rule written beforehand did not name that as a reason to replace.
  - Inference: A start check that never launches on a busy host would have avoided most of the replacements. Both the first and the final sets pass, so the verdict did not depend on them.

- Execution: SEED-091#pr-774-optional-recursion at `8aa0baeb`
  - Timestamp: 2026-12-25T00:35:11+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 083 at this log's revision, slices 4 and 5; correction `8f75a4cb`; merge `4af08f39`.
  - Observed effect: Two series of 48 launches ran, at 00:31 to 01:24 and 03:26 to 04:13. Another session's test suites and benchmark overlapped three launches of the first. They were set aside and replaced under a rule written before the later launches ended. None of the second series was replaced.
  - Observed effect: The first series confirmed a slowdown of JavaScript with `cognitive` at an upper bound of 4.08%, and one launch in it gave +10.14% while the load rose. No rule named load at the end of a launch, so it was kept. After a small correction, the second series passed at 2.19%.
  - Observed effect: The second series waited for a batch of pull requests that changed the same reader, and measured the merged tree, so the landing needed no third series.
  - Inference: The two series differ in correction, baseline and host load, so they do not show how much the correction saved.

## ODF-516 — An oversized-file edit reached delivery without a reorganization decision

<a id="dd-498"></a>
<a id="dd-498--an-oversized-file-edit-reached-delivery-without-a-reorganization-decision"></a>
Former local code: DD-498.

Concrete defect. The file-size check in the refactor checks needs a settled reorganization decision, or the developer's narrow exception, before an edit to a file over 250 lines. Execute-plan's delegation guidance says to carry that decision in the brief. Plan 048 named edits to `test/testNestingDepth.py` (707 lines), `lizard_languages/groovy.py` (672), `test/test_languages/testJavaScript.py` (632) and `CHANGELOG.md` (259) without such a decision. Sibling plan 049 settled its split as slice 1. The coordinator also delivered slice 1, a test-only edit to the 707-line file, under the refactor-pass skip without checking file size.

### Occurrences
- Execution: SEED-078#nd-without-logical-operators. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-516.md#evidence-2026-11-30-lizard-dd-498). Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.
- Execution: SEED-090#lambda-argument-statement-depth. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/81b798e0ad72af42d5b12ece7eb64c998c2f4a74/docs/maintainer/findings/ODF-516.md#evidence-2026-12-21-lizard-dd-498). Source recovery: `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`.

## ODF-622 — A conditional PR takeover was admitted after the contributor had already revised

<a id="dd-499"></a>
<a id="dd-499--a-conditional-pr-takeover-was-admitted-after-the-contributor-had-already-revised"></a>
Former local code: DD-499.

- Execution: SEED-082#ns-plain-else-kotlin-scala

[Account and evidence at ODF-622](https://github.com/terryyin/open-dough/blob/4fa00c92ce212898b57d297bdd6f90f30223b52a/docs/maintainer/findings/ODF-622.md#evidence-2026-12-07-lizard-dd-499).
Source recovery: `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`.

- Execution: SEED-091#pr-845-modified-ccn at `afca855e`
  - Timestamp: 2026-12-24T09:37:25+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 077 at `05f4d81f`, written December 21 against PR head `c0b1a8cd`; PR head `965ac261` of December 23; Take `6d517cc3`; replan `13eaa9da`.
  - Observed effect: The story was taken with the decision to replace the PR's code, after the contributor had rebuilt that code on the landed #800 reader. The start reported a change since the readiness review. Slice 1 compared the heads, the developer chose to merge the PR, and the plan was rewritten before any code was written.

## ODF-141 — Fresh refactor passes on hook-sized slices cost more than they found

<a id="dd-500"></a>
<a id="dd-500--fresh-refactor-passes-on-hook-sized-slices-cost-more-than-they-found"></a>
Former local code: DD-500.

- Execution: SEED-082#forgive-bodyless-declarations
- Execution: SEED-082#forgive-remaining-bodyless-shapes

[Account and evidence at ODF-141](https://github.com/terryyin/open-dough/blob/4fa00c92ce212898b57d297bdd6f90f30223b52a/docs/maintainer/findings/ODF-141.md#evidence-2026-12-07-lizard-dd-500).
Source recovery: `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`.

- Execution: SEED-091#pr-781-ruby-nesting-depth at `f3c117c4`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: Plan 079, slices 1 to 4, commits `f3c117c4`, `9f3467f4`, `65e871e3` and `9bac8bb2`. Event date 2026-12-22.
  - Observed effect: The passes for slices 1 and 2, two verbatim moves already compared line by line, made no edits and used about 63,000 and 54,000 tokens. The passes for slices 3 and 4, which changed behavior, each made small useful edits.
  - Inference: A verbatim move with an accepted text comparison could be a stated reason to skip the pass.

- Execution: SEED-091#go-nesting-depth-remainders at `4b184176`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: unknown
  - Evidence: event date 2026-12-24; plan 084 at this log's revision, slice 1; commits `4b184176` to `85172517`.
  - Observed effect: The pass for slice 1, a two-line product change with one new test file, made no edits and used about 59,000 tokens. The passes for slices 2, 3, 4 and 7 used about 71,000 to 90,000 tokens each, and each made a small useful edit.

- Execution: SEED-091#pr-774-optional-recursion at `8aa0baeb`
  - Timestamp: 2026-12-24T20:33:01+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 083 at this log's revision; commits `8aa0baeb`, `0a3697be`, `738c25c4` and `8f75a4cb`.
  - Observed effect: The passes for slices 1, 2, 3 and 5 made no edits and used about 56,000, 65,000, 96,000 and 48,000 tokens. Slices 1 and 2 were verbatim moves. A review of the merge with master used about 72,000 and found one comment that had come to stand above the wrong line.

## ODF-623 — A plan was assessed ready while its decisive premises predated a changed rule

<a id="dd-501"></a>
<a id="dd-501--a-plan-was-assessed-ready-while-its-decisive-premises-predated-a-changed-rule"></a>
Former local code: DD-501.

- Execution: SEED-082#forgive-remaining-bodyless-shapes

[Account and evidence at ODF-623](https://github.com/terryyin/open-dough/blob/4fa00c92ce212898b57d297bdd6f90f30223b52a/docs/maintainer/findings/ODF-623.md#evidence-2026-12-07-lizard-dd-501).
Source recovery: `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`.

## ODF-640 — Refactor subsystem gate stopped for a placement the plan left implicit <a id="dd-502"></a>

Former local code: DD-502.

- Execution: SEED-088#c-family-ternary-comma

[Account and evidence at ODF-640](https://github.com/terryyin/open-dough/blob/81b798e0ad72af42d5b12ece7eb64c998c2f4a74/docs/maintainer/findings/ODF-640.md#evidence-2026-12-21-lizard-dd-502)
Source recovery: `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`.

- Execution: SEED-091#pr-822-condition-block-nesting at `5e31b82e`
  - Timestamp: 2026-12-21T17:32:48+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-5
  - Open Dough release: 0.3.125
  - Evidence: Plan 072 at `134cb2c0`, slice 1 result; PR #822, merged as `5e31b82e`.
  - Observed effect: Four Lizard sessions started within a minute of each other. The first two series were stopped before any result, because sibling sessions reported a benchmark and a corpus sweep. The third gave all 60 valid launches in three hours, with five replaced for host load and 58 minutes spent waiting for the host to settle.
  - Observed effect: Messages between the sessions settled the order. Each session still wrote its own driver, load check and replacement rule.
  - Inference: This supports the earlier note that a shared runner with one lock per host would avoid most of this.

## DD-503 — Focused Kotlin test split omitted two contributed PR tests

Concrete defect. The story scope required keeping the PR's tests. After the 641-line PR suite was split into focused modules, completion inventory against PR #770 at `7e84e582` found `test_cast_to_parenthesized_type_does_not_take_next_lambda` and `test_anonymous_function_body_with_a_comparison_ends_at_a_comma` missing. Direct observation on `8044d922` already matched the PR assertions. Slice 7 restored the tests at `92e6e3f4`. Intent coverage on `11fa0e74` later Caught the relocated following-`if` promise.

### Occurrences
- Execution: SEED-091#pr-770-kotlin-expression-bodies
  - Timestamp: unknown
  - Tool: Cursor
  - Model: grok-4.7
  - Open Dough release: 0.3.125
  - Evidence: Plan 066 slice 7; conversation inventory on `8044d922` listed both names missing; restored tests in `testKotlinExpressionContinuation.py` and `testKotlinExpressionCallbacks.py`. Event date 2026-12-22.
  - Observed effect: The focused suite passed while two contributed tests were absent. Completion inventory caught the gap before wrap-up. Slice 7 restored both tests; the reader was unchanged.

- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-fable-5-2
  - Open Dough release: 0.3.125
  - Evidence: plan 080 at `314c2270`, slice 7; event dates 2026-12-22 and 2026-12-23.
  - Observed effect: On December 22 a sibling session's suite ran from about 18:10 to 18:20 and spoiled a 12-launch set. The plan had no replacement rule, so one was written before the rerun. One launch of 11.07% then had to be kept by that rule and left `api` inconclusive. On December 23 from 07:21, with loads of 1.4 to 3.6, all 24 launches were kept at the first attempt in 28 minutes.

## DD-504 — Direct Python observations failed until PYTHONPATH was set inside Nix

Other. This repository's analyzer is imported from the checkout. Direct `python` probes need `nix develop -c env PYTHONPATH=. python ...`. Setting `PYTHONPATH` outside Nix, or omitting it, raised `ModuleNotFoundError: lizard`. The same failure recurred after session compaction when the working form had to be reconstructed.

### Occurrences
- Execution: SEED-091#pr-770-kotlin-expression-bodies
  - Timestamp: unknown
  - Tool: Cursor
  - Model: grok-4.7
  - Open Dough release: 0.3.125
  - Evidence: Completion observation retries for `/tmp/kotlin-completion-observe.py`; later successful command `nix develop -c env PYTHONPATH=. python /tmp/kotlin-completion-observe.py`. Event date 2026-12-22.
  - Observed effect: Seed-example and inventory observations failed until the import path was set inside Nix. Passing pytest runs were unaffected.

- Execution: SEED-091#pr-800-ts-call-type-arguments
  - Timestamp: unknown
  - Tool: Cursor
  - Model: grok-4.7
  - Open Dough release: 0.3.125
  - Evidence: Completion observation retries for `/tmp/ts-completion-observe.py` and `/tmp/ts-pr800-gap-observe.py`; later successful command `nix develop -c env PYTHONPATH=. python ...`. Event date 2026-12-22.
  - Observed effect: Direct seed-example observations failed until the import path was set inside Nix. Passing pytest runs were unaffected.

## DD-505 — Remeasure driver aborted valid bound-not-met launches and stopped combining after the first miss

Concrete defect. The paired protocol keeps every valid launch, including bound-not-met, and combines each workload. The first TypeScript remeasure driver used `set -e`, so `paired_benchmark.py` exit 1 on bound-not-met aborted the series. After a later complete series, `combine_launches.py` exit 1 on the `api` confirmed slowdown stopped the driver before it wrote `api-parameters-combined.json` or `cognitive-combined.json`. The coordinator combined those two separately. The driver was later rewritten to keep valid bound-not-met launches and to continue combining after a non-pass.

### Occurrences
- Execution: SEED-091#pr-800-ts-call-type-arguments
  - Timestamp: unknown
  - Tool: Cursor
  - Model: grok-4.7
  - Open Dough release: 0.3.125
  - Evidence: `.git/worktrees/typescript-call-type-arguments-279d/open-dough/evidence/pr800-remeasure/run-remeasure.sh`; first driver used `set -euo pipefail`; later rewrite kept bound-not-met launches and continued after non-pass combine. Event date 2026-12-22.
  - Observed effect: A valid bound-not-met launch stopped the series. A later complete series left two combined files unwritten until they were combined by hand.

## DD-506 — A design was built for four slices before its speed bound was measured

Other. The story named a 3% slowdown bound as the condition for resolving the PR. The plan chose a replacement of the PR's design and placed the 12-launch timing after the behavior slices and the corpus comparison. Two launches of screening on the PR already existed. No launch of the replacement was taken before slice 1.

### Occurrences
- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`
  - Timestamp: 2026-12-22T21:30:09+08:00
  - Tool: Claude Code
  - Model: claude-fable-5-2
  - Open Dough release: 0.3.125
  - Evidence: plan 080 at `314c2270`, slices 1 to 7 and Current decisions; commits `13e97311`, `f0ffe036`, `d8671160`, `d35917b9`, `59ce6428`; merge `a7313b21`.
  - Observed effect: The replacement gave 4.46% [3.92, 4.99] with `nd`, and 3.19% [2.44, 3.95] after one optimization. The developer then chose the PR's design, which gave -2.59% [-2.99, -2.17]. The replacement's production code from three slices was dropped by the merge. Its 25 tests and the corpus method were kept.
  - Inference: One paired launch of a first working hook would have shown the cost of a generator step per token before the other slices. This is the reverse of the practice in DD-403.

## DD-507 — Prose after a Disposition line failed the story obligation check

Other. A story obligation entry in the plan carried one sentence of explanation after its `Disposition:` line. `story-obligations.mjs check` read the sentence as part of the disposition and answered `no-disposition`. Moving the sentence into the slice text passed the check.

### Occurrences
- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-fable-5-2
  - Open Dough release: 0.3.125
  - Evidence: plan 080 at `314c2270`, Story obligations G1 and slice 5; event date 2026-12-23, before commit `8cc5458c`.
  - Observed effect: One delivery attempt stopped, and the entry was rewritten once.
  - Inference: The reason code did not say that trailing text was the cause.

## DD-508 — A conditional slice whose condition is false has no status

Other. The plan format accepts only `planned` and `done` for an ordered slice. A slice that applies only under a condition can end as neither when the condition turns out false.

### Occurrences
- Execution: SEED-091#pr-750-scala-interpolation at `d8482e04`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 078 at `dd920476`, slice 4 "Applies only when slice 1 found #733's Scala counter on master"; `story-obligations.mjs check` answered `unreadable-slices` for `Status: skipped` on 2026-12-24 between 15:49 and 15:51 +08:00; `eb5844d0`.
  - Observed effect: One delivery attempt stopped. The slice was removed from the ordered slices, and its reason and remaining duty moved to Current decisions.
  - Inference: Planning could keep such work as a decision with a trigger until the condition holds.
- Execution: SEED-091#pr-733-statement-breaks at `fe51754e`
  - Timestamp: 2026-12-24T18:18:00+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: plan 082 at `1d2afae0`, slice 4 "Applies only when slice 3 confirms a slowdown"; plan at `b8fcd58b`.
  - Observed effect: No workload was slowed, so the slice was removed from the ordered slices when the plan was revised. No delivery attempt stopped.

## DD-509 — Two sibling stories each split the same oversized file

Other. Two plans that ran at the same time both edited `lizard_ext/cognitive_brace.py`, which was over 250 lines, and each settled its own split. Neither plan named the other's. Source freshness compares the story and the plan, not the production files of sibling branches.

### Occurrences
- Execution: SEED-091#pr-845-modified-ccn at `afca855e`
  - Timestamp: 2026-12-24T14:28:25+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: `cognitive_body_endings.py` at `6dd3a697`; `cognitive_statements.py` at `d83635ec`, 19 minutes later in SEED-091#pr-733-statement-breaks; merge `38121fc5`.
  - Observed effect: #733 landed first. The merge conflicted in `cognitive_brace.py`, and this story's split was dropped because master's already met the limit. The full suite, `make` and the corpus comparison were run again on the merged tree.
  - Inference: The second run of the checks was due anyway, because master had moved. The avoidable cost was one split and one conflict.

## DD-510 — Python 3.8 runs for the first time after the landing

Other. Hosted runs on a branch use only Python 3.13, and `nix develop` has 3.9. Master's run adds 3.8, 3.14 and Windows. A defect that shows only on 3.8 passes every check before the landing and turns master red.

### Occurrences
- Execution: SEED-091#pr-845-modified-ccn at `afca855e`
  - Timestamp: 2026-12-24T19:20:55+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: cause `6dd3a697`; [run 51574202954](https://github.com/terryyin/lizard/actions/runs/51574202954); `.github/workflows/python-app.yml`.
  - Observed effect: 11 tests failed on 3.8 after the landing. `[*generator(tokens), next(tokens)]` reads in another order before 3.9. The branch runs, the full suite on 3.9 and the refactor pass had all passed.
  - Inference: One full suite on 3.8 before the landing takes about 30 seconds and would have caught it.

## DD-511 — A proof run passed on code that the edit had not reached

Other. Agents edited files with a script and started the proof in the same step. When the script changed nothing, the proof ran on the old code. A renaming edit is the risky case, because the old code passes too.

### Occurrences
- Execution: SEED-091#go-nesting-depth-remainders at `4b184176`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: unknown
  - Evidence: event date 2026-12-24; plan 084 at this log's revision, slices 2 and 4; commits `fdcfc920` and `f5333304`; the agents' reports.
  - Observed effect: In slice 2 a run meant as the green proof failed, because the product edit had not been applied. In the refactor pass of slice 4 the first rename had no effect, and its proof passed on the unedited code. Both agents noticed, applied the edit and ran the proof again.
  - Inference: Checking the diff before the proof starts would have shown both. The cost here was two short runs.

## Retention

- Highest allocated local number: 511
- Shared-feedback adoption and compaction recovery (2026-12-21): `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`81b798e0ad72af42d5b12ece7eb64c998c2f4a74:docs/maintainer/findings/`).
- Shared-feedback adoption and compaction recovery (2026-12-07): `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`4fa00c92ce212898b57d297bdd6f90f30223b52a:docs/maintainer/findings/`).
- Shared-feedback adoption and compaction recovery (2026-11-07): `7129516bc5bd9ba57f370a6353ffe0e10eb1c861:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`483d3a1e8f0ea24b929675b9a195faca48ac8f47:docs/maintainer/findings/`).
- Shared-feedback compaction recovery (2026-11-03): `4195708bad2061ebc1c829ebdff7868605b173bb:DearDough.md`; its rows are retained at the linked Open Dough finding owners.
