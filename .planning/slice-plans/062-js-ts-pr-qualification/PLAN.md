# Qualify seven JavaScript and TypeScript PRs on a quiet host

**Identity:** SEED-091#pr-batch-performance-qualification

**Source:** [Qualify seven JavaScript and TypeScript PRs on a quiet host](../../seeds/SEED-091-deferred-pr-corrections.md#pr-batch-performance-qualification)

## Goal and scope

Decide each of the seven TS/JS PRs on correctness and cost against its
actual target. This retains slices 1–7 of the December batch. Scala (8–9),
Rust (10–11) and historical attribution and repair (12–17) have their own
stories. No new reader features, unrelated optimizations or new PRs.
A valid deferral is a useful outcome even if all later work stops.

## Current decisions

The developer authorized guarded hosted merges on December 19. Keep
the plan and smoke-test repair on the established story branch until
wrap-up. The authorization covers each passing head after refreshing
its target, tree and checks. No PR comments. Use the existing
[PR process](../../../.agents/skills/lizard-process-pr/SKILL.md) for review,
guarded delivery and deferral. The [December review](https://github.com/terryyin/lizard/blob/4f81f42d/.planning/seeds/SEED-089-ad-hoc-work.md)
supplies examples and prior decisions. Its combined run cannot clear an
individual head. No new analyzer or benchmark machinery.

## Outside-in proof

Each PR slice owns one decision. Apply the following steps to **each** row.

1. Refresh the packet, discussion, complete delta and current master. Freeze
   head, base and simulated merge tree. Compare the linked report's first code
   sample through `analyze_file.analyze_source_code` on both sides, using
   `FileAnalyzer(get_extensions([name]))` for each metric separately. Run
   the named contributor tests with `nix develop -c python -m pytest` on
   each simulated merge from its own root. Check adjacent functions,
   parameters, CCN and changed shared consumers. Investigate any unexpected
   difference before timing.
2. In a single Nix environment freeze UTF-8 inputs and hashes before timing.
   Include representative ordinary sources alongside reports and controls.
   Use the same JS/TS files for all API rows, including plain JS, TS and
   TSX from pinned real projects. Freeze a broader, mixed-language CLI corpus
   separately. Record revisions and selection before observing durations.
   Check `uptime`, `ps -A -o %cpu,comm` and available memory before and
   during each run on the developer's selected host. Require spare capacity
   and no sustained competing build, browser suite, benchmark or memory
   pressure. Run serially. Retain contaminated runs for diagnosis, leave
   other processes alone and wait for a quiet window before retrying.
3. Use the [paired runner](../../../.agents/skills/lizard-process-pr/references/performance.md)
   on independent checkouts. For each required API row and mixed CLI, use
   absolute paths and a fresh ignored `.planning/evidence/<owner>/` output.
   Set `mode=api` with `extension` unset for plain API or set to the row's
   extension name. Use `mode=cli` with the extension unset for mixed CLI.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$base" --candidate "$merge" --corpus "$inputs" \
  --workload "$mode" --pairs 20 --seconds 4 --limit-pct 3 \
  --out "$result" ${extension:+--extension "$extension"}
```

4. Inspect all pairs, pre/post hashes, loaded module paths, stderr and host
   observations. The worker checks stability of common fields only. Assert
   extension values separately in step 1. Use the unrounded paired 95% upper
   slowdown bound. Every required API must pass (<3%). For a valid miss,
   profile before assigning
   cause, leave the PR open and link the correction with its reproducer and
   interval. Short batches (<1 s), unstable input or noisy conditions leave
   the gate pending. Keep failures and state the changed condition before a
   longer or quieter retry. Resolve mixed CLI regressions before delivery.
5. Run `nix develop -c python -m pytest` and `nix develop -c make` on the
   exact candidate per AGENTS.md and the PR process, including applicable
   hooks, independent refactoring review of owned corrections and current
   required hosted checks. Refresh head, base and tree immediately before
   authorized merge. Invalidate affected evidence on drift. Guard by head
   SHA, verify the landed revision and refresh master for the next decision.
   Missing authority, checks or evidence hold the decision open.
6. Record the literal commands, revisions, host, corpus and harness hashes,
   examples, intervals, gate and merge SHA or linked deferral for each PR
   in its slice. Preserve evidence across resume. Keep raw outputs local.
   Summarize every member. Keep the story open while a decision is pending.

## Premises and observations

On December 18 all seven linked PRs were open against master. At `8efad01a`,
`git merge-tree --write-tree HEAD <head>` (Git 2.50.1) produced these
independent trees. For each, export `lizard.py lizard_core lizard_languages
lizard_ext` with `git archive`. From an empty working directory run
`nix develop -c python`'s interpreter with `-I` in separate processes,
prepend the absolute export path and check imported Lizard module paths.
Pass each report's first code block to the API in step 1 using .js for
#743/#745 and .ts for the rest. Results on base → tree follow.

| Slice | Head | Tree | Observed result |
| --- | --- | --- | --- |
| 1 | d04105fd | 75b5423f | Outer `run` cognitive 1 → 0, inner stays 0 |
| 2 | 12872e2d | 8c9140df | `status` cognitive 0 → 2, CCN stays 3 |
| 3 | f32354f9 | 4672c7b4 | Missing → callback at 6, CCN 2, `read` still at 7 |
| 4 | 7773eebf | 31a56cca | Missing → `catch`, `generic` CCN 2 → 1, `done` retained |
| 5 | 215d4283 | aa070012 | `check` end/CCN 2/1 → 5/2 |
| 6 | 3d1e8341 | 00494dbe | Function starts 1,4,5 → 1,5 |
| 7 | c0f98b2d | f3f233b4 | `label` cognitive 1 → 2, NS and ND stay 0 |

Nix Python 3.9.11, same base and tree 7 separately, seven report files.
`paired_benchmark.Worker` with `receive(), measure(1), request(0)` loaded
each selected checkout, returned positive durations and stable hashes for
plain API, cognitive, NS, ND and CLI. `evaluate` on 20 identical pairs of
(2,2), (2,2.06) and (2,0.5) seconds returned passes, bound-not-met and
inconclusive-short-batches respectively. Reuse this runner and the readers
under ADR 0001, Ubiquitous language for Lizard domain concepts
(`docs/adrs/0001-ubiquitous-language-accepted.md`).

These observations establish discrimination and the local route only.
The preparation host had competing Node and Python work. At the start of
slice 1 verify the selected host, frozen corpora, current packet and access
to current checks. Run a worker cycle on the full inputs first. Hold affected
comparisons and revise the setup if a required route fails. Each later
slice repeats this check on its own live inputs. Prior trees establish
neither stacked compatibility nor a timing or hosted verdict.

## Shared inputs frozen on December 18

Local evidence lives under `.planning/evidence/js091/` in the execution
checkout. `selection.json` records the exact Git revisions, patterns and
limits. Use Git tree order, UTF-8 blobs and relative paths. Hash the
sorted JSON map of relative path to file SHA-256 with Python's
`json.dumps(files, sort_keys=True).encode()`.

- `api/` (88 files) contains all seven opening examples and 11 controls,
  Rails `2b4feede` Action Cable and Active Storage JS sources, and the
  first 28 TS and 20 TSX files under Open Dough `e0d22519` dashboard/src.
  SHA-256 `e3cbb1707ffe116e38c3cf2a72bc1c13aa8558624f762ee7c29e6fa7d371b95d`.
- `cli/` (145 files) adds Rails abstract controller Ruby, Istio
  `8a7ac6f6` pilot Go, Doughnut `d660a930` backend Java and Lizard
  `a8743a6b` core Python. SHA-256
  `e0090421b824fe080e5ef0f94e91a1adbdd1f7d61ae99f0bd752c7e0cc793896`.
- Runner SHA-256 `3dfa267eadc6e94f8ebc48556134951a8702278b301ba88fe1db8fb86c7f6e96`.
  Worker SHA-256 `70ee06914ccf8156fe74570f29b8e92ca3398b7412d6d08fb1ebdb0333b28dda`.

## Execution evidence

On Territory.local (Nix Python 3.9.11), set `F=$PWD/.planning/evidence/js091`
and `B=$HOME/.cache/lizard-SEED-091-edce50d5/$pr`. Step 3 uses
`base=$B/base20`, `merge=$B/merge20`, `inputs=$F/$mode` and
`result=$F/$pr/$id.json`. Result names start with the extension or
plain workload name. Sidecar host logs and the JSON retain the command,
20 pairs, hashes and isolated paths. Commands under the slice clock are
in `git rev-parse --git-path open-dough/evidence`. From the simulated
merge run `nix develop -c python -m pytest` with each slice's test paths,
then without paths, and `nix develop -c make`.

## Ordered slices

### 1. Distinguish nested declarations from recursion (#743)

Type: Behavior
Status: done
Proof: `test/test_extensions/testCognitiveComplexity.py`, including the recursive property value (2). API with `cognitive`.

Behavior: For the nested object method, qualify the change only if both `run` scores are zero and a real recursive call still counts.

**Deferred** to [SEED-091#pr-743-recursion-cost](../../seeds/SEED-091-deferred-pr-corrections.md#pr-743-recursion-cost).
Head `d04105fdcdccf4a8669b4374e3f4dd0ecc05c232` fixes existing scores.
Outer `run` moved from 1 to 0, inner stayed 0, both CCN 1 without
parameters. Recursive property and ternary controls stayed 2 and 3.
[PR checks](https://github.com/terryyin/lizard/actions/runs/49002179488)
passed with web inapplicable.

The original merge on `a8743a6b` passed 4,821 tests but coverage
exposed a socket timeout in the persistent HTTP 500 test. Story commit
[`0f48b089`](https://github.com/terryyin/lizard/actions/runs/50203811537)
lets the deadline expire between attempts and checks the diagnostic and
request count. All 11 smoke tests passed, as did full pytest and make
(4,817 each, 6 skipped). With #743 on `13287037`, both passed 4,821.
On `9b787973`, 4,837 passed and the earlier cognitive and CLI intervals
were [−1.51%, −0.18%] and [−0.77%, +0.52%]. The earlier CLI run
overlapped Scala coverage and was retained for diagnosis.

After Scala #826, base `fd039b3f373b3ff064cb77fff9e15e84e9e58c7d`,
tree `172fe2d127691d371dfcc389fc2707a96a67414e`. The named cognitive
suite passed 168 tests. Full pytest and make passed 4,859 each with 6
skips. Later master `1f85cc9d` (tree `1f9f5aa6`) changed planning only.
The first cognitive interval [−0.80%, +5.96%] overlapped setup and indexing.
After a quiet window the upper bound still missed. The first CLI run
[−1.69%, +1.20%] overlapped another benchmark. Retried after it ended.

| Local result | Paired 95% slowdown | Gate |
| --- | --- | --- |
| cognitivequiet | +1.593% to +3.629% | Miss |
| cliquiet | −0.849% to +0.992% | Pass |

One cProfile corpus pass saw 32,590 calls to the changed cognitive
counter process method (self time 34 → 37 ms). This suggests investigating
the marker check. It does not establish which operation caused the miss.

### 2. Count template conditions (#745)

Type: Behavior
Status: done
Proof: `test/test_extensions/testCognitiveComplexity.py` and `test/test_languages/testTypeScriptDeclarations.py`. Check JS and TS. Plain API and API with `cognitive`.

Behavior: For `status`, verify that the ternary and logical AND contribute two cognitive points together while CCN stays 3.

**Deferred** to [SEED-091#pr-745-template-owner](../../seeds/SEED-091-deferred-pr-corrections.md#pr-745-template-owner).
Base `1f85cc9d`, head `12872e2d`, tree `7e4df5a6`. This existing-metric
fix gives `status` 0 → 2 at CCN 3. On the linked direct template,
callback and outer score [0, 0] → [0, 1] in JSX and TSX. Parentheses,
JS and TS give [1, 0]. `nix develop -c python lizard.py -Ecognitive -Tcognitive_complexity=0 -w direct.tsx`
warns on `outer`. See arrow745 and cli745. Focused 228, full and make
4,866 each with 6 skips, [hosted checks](https://github.com/terryyin/lizard/actions/runs/49618685423)
passed. Wrong warning blocks timing and delivery.

### 3. Recover the class field callback (#811)

Type: Behavior
Status: done
Proof: `test/test_languages/testJavaScriptClassFields.py`. Plain API.

Behavior: Across the newline before `+`, report the line 6 callback with parameter `value` and CCN 2, then `read` on line 7.

**Deferred** to [SEED-091#pr-811-escaped-members](../../seeds/SEED-091-deferred-pr-corrections.md#pr-811-escaped-members).
Base `1f85cc9d`, head `f32354f9`, tree `b44d30b1`. The class-field fix
restores the specified callback and `read`. In the linked example it loses
the escaped method across all four variants. `nix develop -c node --check escaped.js`
passed. `python -I "$merge/lizard.py" -C1 -w escaped.js` lost the line 3
warning. Literal and semicolon controls retain it (cli811). Focused 9,
full and make 4,857 each with 6 skips, [hosted checks](https://github.com/terryyin/lizard/actions/runs/49007565334)
passed. Lost warning blocks timing and delivery.

### 4. Recognize awaited object methods (#818)

Type: Behavior
Status: done
Proof: `test/test_languages/testTypeScriptArrowFields.py`. Plain API.

Behavior: After `await` in a generic async arrow, report `catch`, `done` and `generic` at CCN 1 each.

**Merged** [d154a6c3](https://github.com/terryyin/lizard/commit/d154a6c3b6d9126fdfe5e0534672e66288d3da02).
Verified parents `1f85cc9d` and `7773eebf` and exact tree `bc732e5f`.
TS and TSX now report all three at CCN 1. Only the reported example
changed in the corpus. Focused 16, full and make 4,861 each with 6
skips. [Hosted checks](https://github.com/terryyin/lizard/actions/runs/49008471003)
passed. Playwright disrupted apiq [−4.09%, +6.35%]. After it ended,
apiquiet [−0.249%, +0.944%] and cliq [−1.028%, +2.185%] passed.
Both workers were stable. The preflight stderr glob was wrong, and a
direct byte count confirmed four empty logs.

### 5. Keep escaped names in annotations (#838)

Type: Behavior
Status: done
Proof: `test/test_languages/testTypeScriptMembers.py`. Plain API.

Behavior: In the escaped assertion signature, report `check` through line 5 with CCN 2.

**Deferred** to [SEED-091#pr-838-escaped-generic](../../seeds/SEED-091-deferred-pr-corrections.md#pr-838-escaped-generic).
Base `d154a6c3`, head `215d4283`, tree `9b84cf24`. The annotation fix
restores `check` through 5 at CCN 2 and preserves the #811 control.
`python -I "$merge/lizard.py" --csv "$F/838/ending.ts"` loses `test`
before generic arguments. See cliCSV838 and tsc838. Focused 20,
full and make 4,865 each with 6 skips, [hosted checks](https://github.com/terryyin/lizard/actions/runs/49031274672)
passed. Lost function blocks timing and delivery.

### 6. Exclude generic constraints from the function list (#841)

Type: Behavior
Status: done
Proof: `test/test_languages/testTypeScriptFunctions.py` with TS and TSX. Plain API.

Behavior: For the mapped type in `dual`, report only `dual` and the callback at lines 5–7. Keep both callback parameters.

**Merged** [ee02d541](https://github.com/terryyin/lizard/commit/ee02d541325040778f35749e79ed1313f04b0d4b).
Verified parents `d154a6c3`, `3d1e8341` and tree `a30ebbc6`. Both TS
and TSX lose the spurious function on line 4. The line 5–7 callback
keeps `error` and `cases`, CCN 2. #818 unchanged. Focused 41, full and
make 4,869 each with 6 skips. [Hosted checks](https://github.com/terryyin/lizard/actions/runs/49024396870)
passed. Playwright and ffmpeg interrupted apiq [−12.51%, +5.23%].
After 45 seconds clear, apiquiet [−0.732%, +0.275%] and cliq
[−0.376%, +0.884%] passed with stable hashes.

### 7. Keep generic calls in object properties (#845)

Type: Behavior
Status: done
Proof: `test/test_languages/testTypeScriptAnnotationBoundaries.py`. Plain API, API with `NS` and with `ND` separately. Check shared consumers and reconcile all seven decisions.

Behavior: For `label`, observe cognitive complexity 2 with nesting depth and nested structures both 0. Recheck the updated core marker path on ordinary JS.

**Deferred** to [SEED-091#pr-845-modified-ccn](../../seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn).
Base `ee02d541`, head `c0f98b2d`, tree `4c3e870c`. The call fix gives
`label` cognitive 1 → 2, ND and NS 0. Ordinary JS, #818 and #841 hold.
Compared to `6b7d3c1a`, exact strings bypass marker checks. Marking a C
`if` as a type argument changes CCN 2 → 1. More directly,
`python -I "$merge/lizard.py" -m --csv "$F/845/case.ts"` gives modified
CCN 0, or 2 for `switch`, instead of 1 (cli845). Focused 228, full and
make 4,894 each with 6 skips. [Hosted checks](https://github.com/terryyin/lizard/actions/runs/49649229124)
passed. Incorrect modified CCN blocks timing and delivery.

GitHub reconciliation confirmed the five deferred heads remain open,
and [#818](https://github.com/terryyin/lizard/actions/runs/50412144842)
and [#841](https://github.com/terryyin/lizard/actions/runs/50418239157)
both passed CI on master.

## Learnings

Running a `python -I -c` probe from the base checkout loaded its
`lizard_core` even when the candidate facade was selected. The empty
working directory and module checks above eliminated that contamination.

## Plan review

Slice-plan refinement retained one independent decision per head. The
remaining ten slices moved intact to the other three outcomes. Each slice
uses the same protocol. Review #845's additional marker optimization
against the previously reviewed head. Budget 15 active
minutes each, with command time tracked separately by the slice clock.
Reassess changed behavior or substantial reconciliation before extending
a slice. No remaining slice-specific concern identified.

## Story obligations

### G1. Exact candidate still needs full verification
Reported: slice 1 — "The simulated merge failed make in the HTTP readiness test. The repair is on the story branch."
Story clause: "Verify the example, nearby controls, full checks and current hosted checks."
Disposition: proved by slice 1: December 19 full19 on 0da69376 and hosted run 49002179488. The separate test repair passed story CI and combined743.

### G2. Hosted disposition
Reported: slice 1 — "Competing tests prevented quiet paired observations. The launch has no trunk checkpoint for a qualified merge."
Story clause: "Compare each simulated merge with the master it would enter, one PR at a time on a quiet host."
Disposition: proved by slice 1: cognitivequiet missed the limit, cliquiet passed and the linked #743 correction preserves the open decision.

### G3. Parameter defaults
Reported: slice 4 — "Parameter defaults retain a pre-existing parsing issue on both sides."
Story clause: "Verify the example, nearby controls, full checks and current hosted checks."
Disposition: no user cost "Give seven contributors a decision on their parser fixes": defaults818 shows the same missing catch inside default parameter initializers before and after, including non-generic arrows. The merge introduces no loss on that path and fixes the reported standalone arrow.

## Execution complete

Product advice: keep the existing maintenance direction and queue order.
Two fixes passed the paired gates and landed. Five corrections above
own the unresolved cases. Preserve their controls when evaluating new
heads, especially which function receives a warning and which tokens
contribute to modified CCN. The public API and CLI checks distinguished
these cases even when the contributor suites passed.
