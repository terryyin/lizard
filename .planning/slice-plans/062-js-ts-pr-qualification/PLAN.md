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

Use Trunk Mode (`--trunk`) for the hosted decisions. A preparation record
grants no permission to merge or comment. Use the existing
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

## Ordered slices

### 1. Distinguish nested declarations from recursion (#743)

Type: Behavior
Status: planned
Proof: `test/test_extensions/testCognitiveComplexity.py`, including the recursive property value (2). API with `cognitive`.

Behavior: For the nested object method, qualify the change only if both `run` scores are zero and a real recursive call still counts.

### 2. Count template conditions (#745)

Type: Behavior
Status: planned
Proof: `test/test_extensions/testCognitiveComplexity.py` and `test/test_languages/testTypeScriptDeclarations.py`. Check JS and TS. Plain API and API with `cognitive`.

Behavior: For `status`, verify that the ternary and logical AND contribute two cognitive points together while CCN stays 3.

### 3. Recover the class field callback (#811)

Type: Behavior
Status: planned
Proof: `test/test_languages/testJavaScriptClassFields.py`. Plain API.

Behavior: Across the newline before `+`, report the line 6 callback with parameter `value` and CCN 2, then `read` on line 7.

### 4. Recognize awaited object methods (#818)

Type: Behavior
Status: planned
Proof: `test/test_languages/testTypeScriptArrowFields.py`. Plain API.

Behavior: After `await` in a generic async arrow, report `catch`, `done` and `generic` at CCN 1 each.

### 5. Keep escaped names in annotations (#838)

Type: Behavior
Status: planned
Proof: `test/test_languages/testTypeScriptMembers.py`. Plain API.

Behavior: In the escaped assertion signature, report `check` through line 5 with CCN 2.

### 6. Exclude generic constraints from the function list (#841)

Type: Behavior
Status: planned
Proof: `test/test_languages/testTypeScriptFunctions.py` with TS and TSX. Plain API.

Behavior: For the mapped type in `dual`, report only `dual` and the callback at lines 5–7. Keep both callback parameters.

### 7. Keep generic calls in object properties (#845)

Type: Behavior
Status: planned
Proof: `test/test_languages/testTypeScriptAnnotationBoundaries.py`. Plain API, API with `NS` and with `ND` separately. Check shared consumers and reconcile all seven decisions.

Behavior: For `label`, observe cognitive complexity 2 with nesting depth and nested structures both 0. Recheck the updated core marker path on ordinary JS.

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
