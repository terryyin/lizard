# Count Rust control structures in the function that owns them

**Identity:** SEED-091#pr-861-rust-local-functions

**Source:** [Keep enclosing Rust loops and matches out of local function metrics](../../seeds/SEED-091-deferred-pr-corrections.md#pr-861-rust-local-functions)
and [PR #861](https://github.com/terryyin/lizard/pull/861) at
`f0d14aac674aacba7c123eed777f415950c6b941`.

## Goal and scope

Keep the PR's Rust structure keywords and correct the false NS warning for a
local function. Preserve the enclosing function's depth across that declaration,
the next file's independent state and all non-NS results. Qualify the correction
and resolve #861 under the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
Leave the PR's documented match-guard limitation, #703, #858 and changes to
other languages' results outside this work.

## Current decisions

- Keep the reader's `nested_structure_keywords` hook, also used by Java and
  PHP. The NS extension owns counting. Reuse the function identity that
  `GoLikeStates` and `FileInfoBuilder` already push and restore. Keep each
  Rust function's active counts separate within the extension. One rule
  covers all enclosing structures. Java's brace offset cannot distinguish
  these Rust functions. Keep the existing file reset and other readers' paths.
- Follow [ADR 0001 on domain terms](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  and the [reader guide](../../../.agents/skills/lizard-language-support/SKILL.md).
  Preserve the contributor's history. Preparation grants no authority to
  implement, push to a contributor branch, merge or comment.
- Recheck the actual files after updating from master. Reuse any equivalent
  split already landed by the other Rust stories. Neither is a prerequisite.

## Decisive premises

Observed in disposable source copies in the preparation worktree with Cloud
Python 3.12.14. A is master `f43ffb89`. B is tree `747ab3d3` from
`git merge-tree --write-tree f43ffb89 f0d14aac`. Only the reader's keyword
set and four tests differ. These are observations of the defect. Slice 1
checks the execution host and current inputs before relying on them.

| Operation and input | Result on A and B |
| --- | --- |
| `FileAnalyzer(get_extensions([NestedStructure()])).analyze_source_code('a.rs', source)` with the contributor tests' NS extension, reading `max_nested_structures` in inner, outer, next order | Loop and match arm each give A (1,0,1), B (2,1,1). Moving the declaration above the loop gives A (1,0,1), B (1,1,1). Putting the call inside an if gives A (1,1,1), B (2,2,1). |
| `python lizard.py -ENS --NS 1 -w local.rs` | A exits 0 silently. B warns for inner at line 3 and exits 1. With the later if, B warns for both inner and outer. |
| Python call trace of B at `pile_up_within_block` on the later-if case | Outer, inner, then the same outer object. Before incrementing, inner sees piles [0,1,0,0] and outer resumes at [0,1,0]. Both report `top_nesting_level` 0. |
| Same analyzer after a Rust file cut off inside the loop after inner, then a Rust function with an if, then a C++ function with a switch | Each following function scores 1 on both trees. With and without NS, the seed loop has identical names, lines, NLOC, token counts, parameter counts and CCN on both trees. |
| `python -m unittest test.testNestedStructures` with B's tests on both trees | Exactly four failures on A. For name, count, pick and scoped the scores change from 0,2,1,1 to 1,3,2,0. All 35 tests pass on B despite the false warning. |

## Execution state

- Story Branch Mode on `claude/keep-enclosing-rust-loops-and-matches-out-of-loc`,
  Take published at `93bf0510`. This branch holds the records only. Product
  changes go on the local branch `pr861-publish`, which keeps the PR's history
  and starts with the merge of master `e98844e7` into `f0d14aac` (`c1f7745a`).
- Within the near-future direction: it improves an existing metric for one
  language and changes no external signature.
- PR #822 changes `lizardnd.py`, not this extension. Its execution times on the
  same host first, and slice 4 waits for it to finish.
- On 2026-12-21 the developer authorized slice 5 once every gate passes: push
  to `pr/rust-ns-match-loop`, merge #861 when its hosted checks are green, and
  post a short thank-you comment explaining the changes.

## Ordered slices

### 1. Confirm the reproducer and qualification route on the execution host

Type: Behavior

Status: done

Behavior: Given the current PR and master, establish which warnings users
actually see and whether the correction can be qualified on that host.

Proof: Refresh the head, base, discussion, hosted checks and maintainer edit
access. On the owner's quiet Nix host, repeat the seed CLI and API comparison
on the current merge and run the focused command below. Freeze representative
Rust sources including loops and matches, and a mixed Rust and Python corpus.
Verify that the paired runner loads the intended checkouts on those inputs
with the slice 4 flags. Keep any baseline screen separate from qualification.
Cloud lacked Nix and no benchmark corpus was supplied. If the host or inputs cannot serve
these checks, stop dependent work and revise the proof route. If the symptom
or head changed, reassess the affected slices before editing.

Observed on 2026-12-21 on the owner's Mac (Nix, Python 3.9.11): the head is
unchanged, there is no discussion, its hosted checks pass, and a dry-run push
to the contributor branch is accepted. Master `e98844e7` scores the loop,
declaration above it, match and later-if cases (1,0,1), (1,0,1), (1,0,1),
(1,1,1). The merged tree gives (2,1,1), (1,1,1), (2,1,1), (2,2,1). At
threshold 1 the CLI exits 0 on master and 1 on the merged tree, warning for
`inner` at line 3. The cut-file sequence scores 1 on both, and results without
NS are equal with and without the extension. The focused command passes 212
tests on the merged tree. Two corpora are frozen with SHA-256 lists: 41 Rust
files (877 KB, 162 `loop`, 411 `match`, 60 pairs of local functions) for the
NS API, and those files plus 161 Python files (2.0 MB) for the mixed CLI. The
paired runner loaded the intended checkouts on both. A one-launch screen on
the busy host was too noisy to use.

### 2. Separate scope bookkeeping from token handling

Type: Structure

Status: done

Change: Prepare the files touched by slice 3 for the project's
[250-line check](../../../.agents/skills/dough-post-change-refactor/references/refactor-checks.md#file-size).
Sizes below are from B. Preserve behavior, including the known failure.

- In `lizard_ext/lizardns.py` (254 lines), separate pile operations and
  matching open-if cleanup from token transitions. Keep the extension entry
  point and its Java, indented and implied-semicolon paths intact.
- `RustStates` already moved to `rust_states.py` with #858 and #703. The PR's
  two lines leave `lizard_languages/rust.py` at 281, so move the nested block
  comment flattening and its patterns to their own module. Keep tokenization
  in the reader.
- In `test/testNestedStructures.py` (449), group reader-specific and
  cross-file tests separately from C++ tests. Move the braceless C++ cases
  together to keep the C++ module within the limit. Preserve `process_cpp`
  for `testNestedStructureScopes.py` and collect all moved tests with the
  focused selector.

Proof: Compare collected cases and focused results before and after the
moves. All four PR cases stay green and the seed CLI still reproduces the
warning. Check sizes and imports. Keep the structure change with slice 3
for delivery.

Observed: `b1a5b032` on `pr861-publish` moves the bookkeeping to
`lizard_ext/structure_scopes.py`, comment flattening to
`lizard_languages/rust_comments.py` and the tests to four modules. The same
214 cases give the same results before and after, and the seed warning still
appears. Every touched file is within 250 lines.

### 3. Count only structures in the current Rust function

Type: Behavior

Status: done

Behavior: Analyzing the seed loop, declaration above it or match arm yields
NS (1,1,1). A subsequent if in the loop yields (1,2,1). Restore the outer
count on return from the local function even when both functions have the
same reported nesting level.

Proof: Add failing cases first using the real file analyzer with NS and the
seed's Rust strings. Assert names and scores, then rerun after correction.
At threshold 1 the original CLI must exit 0 silently and the later-if
variant must exit 1 with just the outer warning. Retain the four PR scores
and the cut-file sequence above on one analyzer. Compare function names,
line ranges, NLOC, CCN, tokens and parameters against master with and
without NS. Run the focused tests, then review the complete diff and
refactor within these boundaries.

Observed: `0863e6f7` remembers, for Rust files, the pile index at the first
brace of each function and sums only from there. The new tests failed first
because `inner` scored 2. All promised scores now hold, including the
cut-file sequence, and the focused command passes 223 tests. At threshold 1
`local.rs` is silent with exit 0, and the later-if variant warns only for
`outer` with exit 1. Results without NS match master. The independent
refactor changed names and shared one pattern and one test helper.

Also corrected by the same rule: master counts the `for` of an
`impl Trait for Type` header, or of a `for<'a>` bound in a signature, in the
function body. In the frozen Rust corpus 77 trait methods and 7 bounded
functions score one lower. Python results in the mixed corpus are identical
and no score rose. A `for<'a>` inside a body still counts, as on master.

### 4. Qualify the correction against current master

Type: Behavior

Status: done

Behavior: The corrected head keeps the example results under the project's
local checks and meets the performance budget on representative workloads.

Proof: Run the full checks below. Follow the
[paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md)
on a quiet host against current master. Predeclare 12 fresh launches each,
rotating Rust `--workload api --extension ns` and mixed `--workload cli`
on the frozen inputs, 20 pairs per launch. Combine each set with
`combine_launches.py`. Require each 95% upper slowdown bound strictly below
3%. Preserve raw evidence locally. An inconclusive result or slowdown holds
the merge. The API digest omits NS, so retain slice 3's scores separately.

Declared before the first launch: 12 launches of each workload, alternating
API then CLI. The PR branch now includes master `ff09d4cc`, which has #822, as
`acd8f6c2`. That revision is the candidate and `ff09d4cc` the baseline. A launch
starts after three 10-second samples with under 200% CPU used by other work.
Replace one only for an invalid report, battery power, another Lizard
measurement, or a mean above 300% CPU used by other work during it. Results
play no part in that choice. The run follows PR #745's timing on this host and
does the full checks first.

Observed on `acd8f6c2`: the full suite and `make` each pass 4985 tests with 6
skipped. Over 12 launches the 95% interval of the slowdown is -1.24% to 1.08%
for the Rust NS API and -0.62% to 1.75% for the mixed CLI, so both pass. One
API and two CLI launches were replaced for a mean above 300% CPU used by other
work. The example scores and warnings hold on this revision. Master then
gained #745, which changes only JavaScript, TypeScript and cognitive
complexity code, so this proof still applies. Hosted checks cover the merge.

### 5. Resolve the verified PR

Type: Behavior

Status: done

Behavior: The contributor gets a decision tied to the tested revision.
Users get the corrected results on master after an authorized merge.

Proof: With delivery authority, update the contributor branch without
rewriting history or use a linked replacement if needed. Check the final
head, base, applicable hosted jobs and review findings. Repeat affected
proof after any change. Guard an authorized merge by exact head SHA and
repeat the seed CLI on updated master. Otherwise leave the PR open with
the precise unmet gate. Only post externally with permission.

Observed: `acd8f6c2` was pushed to the contributor branch without rewriting
history. Its hosted checks passed on that head, and #861 merged as `8ee9cab4`
with that head SHA as the guard. On that master the example scores and both
CLI cases hold, and the focused tests pass. The
[thank-you comment](https://github.com/terryyin/lizard/pull/861#issuecomment-7917608087)
explains the correction and the lower trait method scores.

## Execution complete

Product advice: no change. The delivered scores match the story, and the
review found nothing to correct. A `for<'a>` type inside a function body still
counts as a structure, as it did before; no user has reported it.

## Verification

Run serially, as required by [AGENTS.md](../../../AGENTS.md) and the PR
process. The first command covers slices 1–3. Slice 4 owns the full checks.

```sh
nix develop -c python -m pytest -q test/test*NestedStruct*.py test/test_languages/*[Rr]ust*.py
nix develop -c python -m pytest
nix develop -c make
```

## Plan review

Slice-plan refinement was unnecessary because the structure work directly
supports one counting rule and each later gate has separate proof.
Slice 1 bounds the host and input checks. Review found no remaining
slice-specific concerns.
