# Accept the nesting depth fix for condition blocks

**Identity:** SEED-091#pr-822-condition-block-nesting

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-822-condition-block-nesting)
and [PR #822](https://github.com/terryyin/lizard/pull/822) at
`9ff06b10e16d39f51c48f6e19bdbd2b5d2cb4338`.

## Goal and scope

Decide PR #822 on its current head. ND should keep the levels around a block
inside a condition, at a cost below 3%. The contributor has since merged the
two `#if` trackers that deferred this PR, so no correction is planned. Other
languages' ND and conditions opened in two separate `#ifdef` blocks are out.

## Current decisions

- Accept the contributor's head if slice 1 passes. It fits the near-future
  direction: it fixes an existing metric and changes no external signature.
- Keep its design. `CLikeReader` reads each directive once, through
  `_conditional_branch`. ND and the C# expression body each supply what to
  save and restore. `has_expression_blocks` is now a reader property. ND still
  adds `save_branch_depth` to the context, as it adds its other methods, and
  the reader asks for it only there.
- Accept one limit. If `#ifdef X` and a separate `#ifndef X` each open the
  same `if (`, one parenthesis never closes and every later block adds a
  level. A sample with depth 1 gives 2 on master and 5 on the merge. No
  function in the corpus below has this form. Mention it in the review.
- Accepting the head needs no owned edit. The merge takes `lizardnd.py` from
  345 to 375 lines, over the 250-line check. If a correction edits it, first
  move `NDFileInfoAddition`, the brace classes and the patching unchanged to
  their own module. Keep `LizardExtension` where it is. The ND tests are the
  preserved proof.
- PR #667 also edits `csharp.py` and may land first. The two merge without
  conflicts, and the combined tree passes the focused tests. Neither waits.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 20 under Nix Python 3.9.11 on an Apple M4 Max, in
`git archive` exports of master `c122a084` and of merge tree `95aa3053`
(`git merge-tree --write-tree c122a084 9ff06b10`, no conflicts).

| Consuming operation | Result |
| --- | --- |
| `python lizard.py -End -N 1 -w allowed.cpp` on the seed's file | The merge warns with 2 ND and exits 1. Master is silent and exits 0. |
| `FileAnalyzer(get_extensions([ND()])).analyze_source_code` on the Java, Objective-C, compound literal, statement expression and split `#ifdef` examples | Merge 2, 2, 2, 2 and 1. Master 1, 1, 1, 1 and 2. The next function is 0 in each. |
| The PR's `testConditionLambdaDepth.py` on master | 9 of 15 tests fail. All pass on the merge. |
| The same analyzer on 9,932 files of zlib, curl, Redis, Folly, fmt, SDWebImage, AFNetworking, Guava, Commons Lang, command-line-api and Newtonsoft.Json | No errors in 144,402 functions. ND changes in 180 and nothing else does. None are in C# or Objective-C. The 22 changes read, among them the largest and every one in C, are corrections. |
| `inflate` in zlib and `lzf_compress` in Redis, whole and with the first or last side of each conditional removed by a script | `inflate`: merge 6 whole, 6 and 5 by side, master 11 whole. `lzf_compress`: merge 5 in all three, master 4. |
| The same files without ND, and without ND after its module is loaded | Both trees equal master. |
| `python -m pytest` and `make` on the merge | 4,922 passed, 6 skipped. `make` exits 0. |
| C# and ND tests on master `c122a084` plus #667 `566b1598` plus this head | 109 passed. |
| `gh pr view 822` | Open, mergeable, maintainer edits allowed, no reviews, checks pass with web skipped. |

**The cost, settled by slice 1.** When this was planned, nothing had been
measured here. The contributor measured this same head merged into master
`1573bcb4` on Python 3.13.15:

| Workload | Contributor's 95% interval |
| --- | --- |
| `api` with `nd`, 55 Folly files, 60 pairs | −0.19% to +1.28% |
| `api`, the same files, 20 pairs | +0.01% to +1.12% |
| `api` with `nd`, 67 C# files, 20 pairs | +0.05% to +1.15% |
| `api` with `nd`, 60 Java files, 20 pairs | −0.27% to +1.28% |
| `cli` with `nd`, 52 JS, TS and Python files, 20 pairs | −0.27% to +0.98% |

These suggested the bound holds. They use another interpreter and an older
master, and they are not 12 fresh launches. Slice 1's result settles it.

## Ordered slices

### 1. Show that analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the PR merged with current master, when Lizard analyzes
C-family, Java or C# code through the API or a mixed tree through the CLI, the
paired 95% upper slowdown bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 2 does not
start. Profile the merge, and either correct the owner of the cost or leave the
PR open with the figures.

1. Refresh the PR head, discussion, checks and master. If `lizard.py`,
   `lizard_core/`, `lizard_languages/`, `lizard_ext/` and the tests in the new
   merge match the trees above, reuse the table's results. Otherwise repeat
   what the change affects.
2. Freeze four corpora of UTF-8 files, because the runner stops on anything
   else. C-family: zlib's top directory, fmt's `include/`, Folly's
   `folly/futures` and SDWebImage's `SDWebImage/Core`. Java: Commons Lang's
   `src/main/java`. C#: command-line-api's `src/System.CommandLine`. Mixed: all
   three plus Lizard's own packages.
3. Run 12 fresh launches of each comparison against current master, in
   rotation, with a new `--out` each.

| Corpus | Workload |
| --- | --- |
| C-family | `api --extension nd` |
| C-family | `api` |
| Java | `api --extension nd` |
| C# | `api --extension nd` |
| Mixed | `cli` |

Proof: `combine_launches.py` reports `passes` for each of the five comparisons
under the [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Result, December 21: all five comparisons pass. Baseline master `e98844e7`,
candidate merge tree `e9ae9e5b` (`9ff06b10` into it), Nix Python 3.9.11,
Apple M4 Max on AC power, 12 launches each.

| Comparison | Files | Change | 95% interval |
| --- | --- | --- | --- |
| C-family `api` with `nd` | 227 | +0.53% | +0.14% to +0.92% |
| C-family `api` | 227 | −0.13% | −1.69% to +1.45% |
| Java `api` with `nd` | 264 | −0.48% | −1.92% to +0.99% |
| C# `api` with `nd` | 74 | −0.43% | −1.14% to +0.28% |
| Mixed `cli` | 708 | +0.17% | −0.12% to +0.46% |

- The first C-family `api` and Java launches read −7%. Without them the upper
  bounds are +1.17% and +0.80%, so the verdicts do not rest on them.
- Other projects used the host. Each launch waited until other processes were
  below 200% CPU. Five more launches were replaced under a rule written before
  any result: other processes averaged above 300% CPU during them.
- Master had gained #667 (C#) and #703 (Rust) since the table above, so the
  affected checks ran again on the new merge: 4,970 tests pass and 6 skip,
  `make` exits 0, and every key example of the seed gives its expected ND.
- On these corpora nothing changes without ND. With ND, 7 functions change,
  all outside C#, and only in their ND.
- Review of the complete diff found no defect. No code was changed.

Condition: a quiet host on AC power with nothing else running, for 60 launches
of one to two minutes each. Check with `uptime` and `pmset -g batt`, and check
for other Lizard sessions: several sibling PRs also need this host for timing.
On a busy host, defer this slice.

### 2. Report the nesting around condition blocks on master

Type: Behavior

Status: done

Behavior: When a condition holds a block, Lizard on master with `-End` reports
the levels around it and leaves the next function alone. PR #822 is merged, or
stays open with a reproducible reason.

1. Review the complete diff against the current decisions. A confirmed defect
   gets a failing example and a small correction on the contributor's branch if
   it fits this slice, and production changes reopen slice 1. Otherwise the PR
   stays open with a linked correction.
2. Run the full checks below on the final merge. Merge with the exact head SHA
   as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples on updated master, the first one through
   the CLI.

Result, December 21: the developer approved the merge and a comment. PR #822
is merged as `5e31b82e`, guarded by head `9ff06b10`, with its hosted checks
green. The [comment](https://github.com/terryyin/lizard/pull/822#issuecomment-7912695670)
names the accepted `#ifdef` / `#ifndef` limit. `lizard.py`, `lizard_core/`,
`lizard_languages/`, `lizard_ext/` and `test/` on master equal the tree slice 1
qualified, so its full runs stand. On master, `allowed.cpp` warns with 2 ND and
exits 1, the other key examples give their expected ND, `inflate` gives 6, and
the 109 focused tests pass.

Proof: the seed's key examples on the merged revision and the contributed
tests. They discriminate: master gives 1 for `allowed` and fails 9 of them.

## Execution complete

Product advice: no change. PR #822 delivers the story's goal within its cost
bound, and no correction is needed. Conditions opened in two separate `#ifdef`
/ `#ifndef` blocks stay out of scope: none of the 9,932 files checked has one.

## Verification

```sh
nix develop -c python -m pytest -q test/testConditionLambdaDepth.py test/testNestingDepth.py test/test_languages/testCsharp.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process. Reuse the results above while the merge tree is unchanged.

## Plan review

Slice-plan refinement was not needed: one measurement, then one PR decision,
each with its own proof. The only remaining concern is the open cost premise,
which slice 1 bounds.
