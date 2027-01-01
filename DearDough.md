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
- Execution: SEED-097#ruby-inline-modifier-before-end at `d255622d`. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-516.md#evidence-2026-12-27-lizard-dd-490). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.
- Execution: SEED-091#pr-750-scala-interpolation at `d8482e04`. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-516.md#evidence-2026-12-27-lizard-dd-490). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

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

- Execution: SEED-097#ruby-inline-modifier-before-end at `d255622d`. [Account and evidence at ODF-550](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-550.md#evidence-2026-12-27-lizard-odf-550). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.
- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`. [Account and evidence at ODF-550](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-550.md#evidence-2026-12-27-lizard-odf-550). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Response: SEED-105#shared-timing-series-runner at `d5d0b4b6` adds one shared command, `timing_series.py`. Its first real series settled a 3% gate on the busy shared host in 79 minutes, with 12 launches kept and 13 replaced for load. Still to observe: in the next three timed qualifications no session writes its own driver, load check or replacement rule, and no two series overlap.

- Execution: SEED-102#go-declaration-without-body at `d38d8152`
  - Timestamp: 2026-12-27T15:31:25+08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: commit `d38d8152`; the slice clock's first proof run at this time followed the coordinator's own edit; 0.8 active minutes in all.
  - Observed effect: The coordinator wrote the only slice of a planned story itself. An independent agent did the refactor pass.
  - Inference: `delegation.md` allows local work "only for a single interactive slice". The coordinator took a one-slice plan in a background session as that case. "Interactive" does not say whether this fits.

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

- Execution: SEED-091#pr-811-escaped-members at `d3c5435b`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-838-escaped-generic at `0f2c3a06`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-703-rust-braced-return-types at `7708c1c7`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-667-csharp-interpolation at `566b1598`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-745-template-owner at `cfb07b47`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-861-rust-local-functions at `0863e6f7`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-800-ts-call-type-arguments. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-733-statement-breaks at `fe51754e`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-845-modified-ccn at `afca855e`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-774-optional-recursion at `8aa0baeb`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.
- Execution: SEED-091#pr-822-condition-block-nesting at `5e31b82e`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.
- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`. [Account and evidence at ODF-557](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-557.md#evidence-2026-12-27-lizard-odf-557). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## ODF-516 — An oversized-file edit reached delivery without a reorganization decision

<a id="dd-498"></a>
<a id="dd-498--an-oversized-file-edit-reached-delivery-without-a-reorganization-decision"></a>
Former local code: DD-498.

Concrete defect. The file-size check in the refactor checks needs a settled reorganization decision, or the developer's narrow exception, before an edit to a file over 250 lines. Execute-plan's delegation guidance says to carry that decision in the brief. Plan 048 named edits to `test/testNestingDepth.py` (707 lines), `lizard_languages/groovy.py` (672), `test/test_languages/testJavaScript.py` (632) and `CHANGELOG.md` (259) without such a decision. Sibling plan 049 settled its split as slice 1. The coordinator also delivered slice 1, a test-only edit to the 707-line file, under the refactor-pass skip without checking file size.

### Occurrences
- Execution: SEED-078#nd-without-logical-operators. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/dcd394e7534f5983b69531653f4b8dd26a64a36f/docs/maintainer/findings/ODF-516.md#evidence-2026-11-30-lizard-dd-498). Source recovery: `2813a074e3be6a2d45a54d89dd178f392d9bb3a9:DearDough.md`.
- Execution: SEED-090#lambda-argument-statement-depth. [Account and evidence at ODF-516](https://github.com/terryyin/open-dough/blob/81b798e0ad72af42d5b12ece7eb64c998c2f4a74/docs/maintainer/findings/ODF-516.md#evidence-2026-12-21-lizard-dd-498). Source recovery: `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`.
- Execution: SEED-104#gitignore-as-git at `8a1c0529`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: 2026-12-28; plan 086 at `eac13314`, Architecture: "No file that the plan expects to edit is over the file-size check"; `test/testFilesFilter.py` had 437 lines at the PR head that the plan reviewed.
  - Observed effect: The refactor pass stopped after the correction was proved, and the developer had to allow the size before the commit.
  - Inference: The plan may have judged the file size on master, where the file has 229 lines, and not on the contributor's head that the correction edits.

## ODF-622 — A conditional PR takeover was admitted after the contributor had already revised

<a id="dd-499"></a>
<a id="dd-499--a-conditional-pr-takeover-was-admitted-after-the-contributor-had-already-revised"></a>
Former local code: DD-499.

- Execution: SEED-082#ns-plain-else-kotlin-scala

[Account and evidence at ODF-622](https://github.com/terryyin/open-dough/blob/4fa00c92ce212898b57d297bdd6f90f30223b52a/docs/maintainer/findings/ODF-622.md#evidence-2026-12-07-lizard-dd-499).
Source recovery: `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`.

- Execution: SEED-091#pr-845-modified-ccn at `afca855e`. [Account and evidence at ODF-622](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-622.md#evidence-2026-12-27-lizard-odf-622). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## ODF-141 — Fresh refactor passes on hook-sized slices cost more than they found

<a id="dd-500"></a>
<a id="dd-500--fresh-refactor-passes-on-hook-sized-slices-cost-more-than-they-found"></a>
Former local code: DD-500.

- Execution: SEED-082#forgive-bodyless-declarations
- Execution: SEED-082#forgive-remaining-bodyless-shapes

[Account and evidence at ODF-141](https://github.com/terryyin/open-dough/blob/4fa00c92ce212898b57d297bdd6f90f30223b52a/docs/maintainer/findings/ODF-141.md#evidence-2026-12-07-lizard-dd-500).
Source recovery: `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`.

- Execution: SEED-091#pr-781-ruby-nesting-depth at `f3c117c4`. [Account and evidence at ODF-141](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-141.md#evidence-2026-12-27-lizard-odf-141). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#go-nesting-depth-remainders at `4b184176`. [Account and evidence at ODF-141](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-141.md#evidence-2026-12-27-lizard-odf-141). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-091#pr-774-optional-recursion at `8aa0baeb`. [Account and evidence at ODF-141](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-141.md#evidence-2026-12-27-lizard-odf-141). Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

- Execution: SEED-102#go-declaration-without-body at `d38d8152`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: 2026-12-27; commit `d38d8152`, 22 changed lines in `lizard_languages/go.py`; the agent's usage record.
  - Observed effect: The pass used 58,098 tokens and 115 seconds, and reran the full suite. It changed one docstring that the slice had made misleading.
  - Inference: The docstring fix was worth having. The coordinator had already removed the one duplication before the pass.

- Execution: SEED-105#shared-timing-series-runner at `518a9470`
  - Timestamp: 2026-12-31, 10:12 to 11:53 +08:00
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: six passes, one per slice, before `518a9470`, `e7ac5587`, `c2cb453e`, `f26b1442`, `155fcf00` and `ac821dcf`; the agents' usage records.
  - Observed effect: The passes used 61,331, 70,700, 69,327, 71,609, 69,337 and 68,001 tokens. Three of them (slices 1, 3 and 5) changed only names or one shared helper in test support. The other three split a test file at its size limit, split a function with three nested loops, and restored a rule that the new guidance had dropped. The coordinator had named the first two as candidates before the pass.
  - Inference: The slices took 1.5 to 4.2 active minutes each, so a pass often cost about as many tokens as the slice's implementation (70,296 to 104,488).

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

## ODF-457 — Focused Kotlin test split omitted two contributed PR tests <a id="dd-503"></a>

Former local code: DD-503.

Concrete defect. The story scope required keeping the PR's tests. After the 641-line PR suite was split into focused modules, completion inventory against PR #770 at `7e84e582` found `test_cast_to_parenthesized_type_does_not_take_next_lambda` and `test_anonymous_function_body_with_a_comparison_ends_at_a_comma` missing. Direct observation on `8044d922` already matched the PR assertions. Slice 7 restored the tests at `92e6e3f4`. Intent coverage on `11fa0e74` later Caught the relocated following-`if` promise.

- Execution: SEED-091#pr-770-kotlin-expression-bodies

[Account and evidence at ODF-457](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-457.md#evidence-2026-12-27-lizard-dd-503)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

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

## ODF-651 — A design was built for four slices before its speed bound was measured <a id="dd-506"></a>

Former local code: DD-506.

- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`

[Account and evidence at ODF-651](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-651.md#evidence-2026-12-27-lizard-dd-506)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## ODF-381 — Prose after a Disposition line failed the story obligation check <a id="dd-507"></a>

Former local code: DD-507.

- Execution: SEED-091#pr-820-go-if-initializers at `13e97311`

[Account and evidence at ODF-381](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-381.md#evidence-2026-12-27-lizard-dd-507)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## ODF-284 — A conditional slice whose condition is false has no status <a id="dd-508"></a>

Former local code: DD-508.

- Execution: SEED-091#pr-750-scala-interpolation at `d8482e04`
- Execution: SEED-091#pr-733-statement-breaks at `fe51754e`

[Account and evidence at ODF-284](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-284.md#evidence-2026-12-27-lizard-dd-508)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## ODF-429 — Two sibling stories each split the same oversized file <a id="dd-509"></a>

Former local code: DD-509.

- Execution: SEED-091#pr-845-modified-ccn at `afca855e`

[Account and evidence at ODF-429](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-429.md#evidence-2026-12-27-lizard-dd-509)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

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

## ODF-652 — A proof run passed on code that the edit had not reached <a id="dd-511"></a>

Former local code: DD-511.

- Execution: SEED-091#go-nesting-depth-remainders at `4b184176`

[Account and evidence at ODF-652](https://github.com/terryyin/open-dough/blob/54445a8fc0d485f8d6336a41ee9d60e9f8f1abef/docs/maintainer/findings/ODF-652.md#evidence-2026-12-27-lizard-dd-511)
Source recovery: `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`.

## DD-512 — "None yet." under Story obligations fails the obligation check

Concrete defect. `story-obligations.md` says that a plan without obligations has zero entries. A plan written ready for execution had the section with only "None yet.", and the script refused it. ODF-381 is another refusal of prose by the same script.

### Occurrences
- Execution: SEED-102#go-declaration-without-body at `d38d8152`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: 2026-12-27; plan 085 at `c67b9cb5`, last section; `story-obligations.mjs list --slice 1` answered `malformed-obligations-section`.
  - Observed effect: Delegation and delivery were refused until the coordinator removed the section from the plan.
  - Inference: Planning did not run the check on the plan that it assessed as ready.
- Execution: SEED-104#gitignore-as-git at `8a1c0529`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: 2026-12-28; plan 086 at `eac13314`, last sections; `story-obligations.mjs list --slice 1` answered `malformed-obligations-section`.
  - Observed effect: The coordinator removed the line from the plan before the first delegation. Nothing was reworked.
  - Inference: A second plan assessed as ready with this line, one day after the first, points at planning rather than at one plan.

## DD-513 — A plan named the steps of a drop that a shared helper already did

Other. The plan told the implementer to call two low-level operations "as the other readers drop theirs". `GoLikeStates`, the base class of the changed reader, already had `_abandon_bodyless_declaration`, which makes both calls and corrects two counts.

### Occurrences
- Execution: SEED-102#go-declaration-without-body at `d38d8152`
  - Timestamp: unknown
  - Tool: Claude Code
  - Model: claude-opus-5-6
  - Open Dough release: 0.3.125
  - Evidence: 2026-12-27; plan 085 at `c67b9cb5`, Current decisions; `lizard_languages/golike.py`; the helper came with `72455e6a`, before the plan's premise revision `985e59e7`.
  - Observed effect: The coordinator found the helper when it read the base class, and used it. Nothing was reworked.
  - Inference: The scratch attempt proved the behavior, so no step in planning asked what the base class already offered.

## Retention

- Highest allocated local number: 513
- Shared-feedback adoption and compaction recovery (2026-12-27): `985e59e7f5473ad83031c70dca00fd1ef84c8970:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`54445a8fc0d485f8d6336a41ee9d60e9f8f1abef:docs/maintainer/findings/`).
- Shared-feedback adoption and compaction recovery (2026-12-21): `038f924081d531a9f19a838811dfe856f972da02:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`81b798e0ad72af42d5b12ece7eb64c998c2f4a74:docs/maintainer/findings/`).
- Shared-feedback adoption and compaction recovery (2026-12-07): `9d7d226098a950ac998274e41b2038f07e6329de:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`4fa00c92ce212898b57d297bdd6f90f30223b52a:docs/maintainer/findings/`).
- Shared-feedback adoption and compaction recovery (2026-11-07): `7129516bc5bd9ba57f370a6353ffe0e10eb1c861:DearDough.md`; its rows are retained at the linked Open Dough finding owners (`483d3a1e8f0ea24b929675b9a195faca48ac8f47:docs/maintainer/findings/`).
- Shared-feedback compaction recovery (2026-11-03): `4195708bad2061ebc1c829ebdff7868605b173bb:DearDough.md`; its rows are retained at the linked Open Dough finding owners.
