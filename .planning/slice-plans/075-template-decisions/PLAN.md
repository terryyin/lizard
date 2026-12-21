# Accept the template decision fix for JavaScript and TypeScript

**Identity:** SEED-091#pr-745-template-owner

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-745-template-owner)
and [PR #745](https://github.com/terryyin/lizard/pull/745) at
`c6ce7380d15cf9f54dfa7d8c4328e62b56624ac2`.

## Goal and scope

Decide PR #745 on its current head. Conditions inside `${}` should count for
the function they belong to, at a cost below 3%. The contributor has since
corrected the callback attribution that deferred this PR, so no correction is
planned. Multi-line template text in unbraced bodies and custom TSX readers
are out.

## Current decisions

- Accept the contributor's head if slice 1 passes. It fits the near-future
  direction: it fixes existing metrics and changes no external signature.
- Keep its design. The reader already scans `${}` for CCN and now hands the same
  tokens to the cognitive counter through `observe_interpolations`. It consumes
  a token before counting the conditions inside it, so a callback is entered
  first.
- Accept one limit. After a line break in template text, an unbraced `if` or
  ternary around the template no longer adds nesting. A nested ternary there
  scores 2 instead of 3. Master gives 1, and closes the structure early in the
  same way. Mention it in the review.
- Accepting the head needs no owned edit. It adds 23 lines to `typescript.py`
  (577) and 48 to `javascript_functions.py` (492), both already over the 250-line
  check. If a correction edits them, use the seams in slice 3 of the
  [plan for #800](../061-typescript-call-type-arguments/PLAN.md) for the first,
  and move the interpolation functions to `javascript_templates.py` for the
  second. The tests named below are the preserved proof.
- PRs #804 and #864 also edit these files and may land first. Each merges with
  this head without conflicts. Neither waits.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 21 under Nix Python 3.9.11 in `git archive` exports of master
`e98844e7` and of merge tree `a332c37b`
(`git merge-tree --write-tree e98844e7 c6ce7380`, no conflicts).

| Consuming operation | Result |
| --- | --- |
| `python lizard.py -Ecognitive -Tcognitive_complexity=0 -w` on `callback.jsx` and `callback.tsx` | The merge warns about `(anonymous)` with 2 CCN and exits 1. Master is silent and exits 0. |
| `FileAnalyzer(get_extensions(['cognitive']))` on the seed's examples and 13 more shapes in JS, JSX, TS, TSX, Vue and Svelte | The merge gives the seed's values, the same in every language. |
| The same call with `cognitive`, `nd` and `ns` on 10,183 files with templates from Axios, Mongoose, Excalidraw, MUI, SvelteKit, Vue, shadcn/ui, Cal.com, Next.js and Grafana | 131,683 functions and no errors. Cognitive complexity changes in 1,069 and CCN in 16, all in TSX. Nothing else changes. |
| The 752 changed JS, JSX, TS and TSX files, each compared with a copy where the TypeScript parser replaced every template by an array of its expressions | Cognitive complexity differs in one function of 15,217, through the accepted limit, and one could not be matched by line. On master 1,068 differ. |
| The same files without extensions | All default metrics equal those with extensions, on both trees. |
| The PR's two changed test files on master | 13 tests fail. All pass on the merge. |
| `python -m pytest` and `make pep8` on the merge | 4,967 passed, 6 skipped. `pep8` passes. |
| JavaScript, TypeScript, TSX, Vue, Svelte and cognitive tests with #864 `c1167acb` merged too | 2,215 passed, 4 skipped. |
| `gh pr view 745` | Open, mergeable, maintainer edits allowed, no reviews, checks pass with web skipped. |

**Settled by slice 1: the cost.** Another session was timing on this host, so nothing was
measured here. The contributor measured this head merged into master `c725776a`
on Python 3.13.15, with 12 launches of 20 pairs each:

| Workload | Contributor's 95% interval |
| --- | --- |
| `api`, 120 files of Axios, Mongoose and VS Code | −0.38% to +0.58% |
| `api` with `cognitive`, the same files | +0.13% to +1.31% |
| `cli`, 52 files of these and Lizard | −0.09% to +0.39% |

These suggest the bound holds. They did not settle it: they use another
interpreter, and master's cognitive counter and TypeScript states have changed
since. Slice 1 has the measurement that did.

## Ordered slices

### 1. Show that analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the PR merged with current master, when Lizard analyzes
JavaScript and TypeScript through the API or a mixed tree through the CLI, the
paired 95% upper slowdown bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 2 does not
start. Profile the merge, and either correct the owner of the cost or leave the
PR open with the figures.

1. Refresh the PR head, discussion, checks and master. If `lizard.py`,
   `lizard_core/`, `lizard_languages/`, `lizard_ext/` and the tests in the new
   merge match the trees above, reuse the table's results. Otherwise repeat
   what the change affects.
2. Freeze two corpora of UTF-8 files, because the runner stops on anything
   else. Script: Axios's and Mongoose's `lib/`, Excalidraw's
   `packages/excalidraw` and Vue's `packages/runtime-core/src`, so that JS, TS
   and TSX all have templates. Mixed: the same files plus Lizard's own packages.
3. Run 12 fresh launches of each comparison against current master, in
   rotation, with a new `--out` each.

| Corpus | Workload |
| --- | --- |
| Script | `api` |
| Script | `api --extension cognitive` |
| Mixed | `cli` |

Proof: `combine_launches.py` reports `passes` for each of the three comparisons
under the [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Result, December 21: all three pass. The base was master `1b0d1016`, whose
production files and tests equal those of `e98844e7`. The candidate was merge
tree `23913afc`, equal in the same way to `a332c37b`.

| Comparison | Change | 95% interval |
| --- | --- | --- |
| Script, `api` | +0.37% | −0.31% to +1.07% |
| Script, `api` with `cognitive` | +0.19% | −0.63% to +1.01% |
| Mixed, `cli` | +0.09% | −0.57% to +0.76% |

The whole directories took 18 s a pass, so a launch would have needed about 15
minutes. Before any timing, the script corpus became every 8th file by sorted
path within each project and suffix: 127 files, 37 with interpolations. Lizard's
packages stayed whole. One `api` launch was replaced under the rule set before
timing, because other processes averaged 306% CPU during it. Its own interval
played no part.

Condition: a quiet host on AC power with nothing else running, for 36 launches
of one to two minutes each. Check with `uptime` and `pmset -g batt`, and check
for other Lizard sessions: several sibling PRs also need this host for timing.
On a busy host, defer this slice.

### 2. Report template decisions in their own function on master

Type: Behavior

Status: done

Behavior: When a template literal holds a condition, Lizard on master counts it
for the function or callback it belongs to. PR #745 is merged, or stays open
with a reproducible reason.

1. Review the complete diff against the current decisions. A confirmed defect
   gets a failing example and a small correction on the contributor's branch if
   it fits this slice, and production changes reopen slice 1. Otherwise the PR
   stays open with a linked correction.
2. Run the full checks below on the final merge. Merge with the exact head SHA
   as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples on updated master, the first one through
   the CLI in both variants.

Result, December 21: the developer approved the merge, and PR #745 is merged as
`cfb07b47`, guarded by head `c6ce7380` with its hosted checks green. Its tree is
`5a4a1824`, the one that passed the full pytest run (4,982 passed, 6 skipped)
and `make`, with pylint at 9.10. The diff review found no defect. #822 landed
after slice 1 and touches no code that JavaScript or TypeScript analysis uses,
so the timing stands. On the merged revision all key examples give the seed's
values in JS, JSX, TS and TSX, and `callback.jsx` and `callback.tsx` each warn
about the callback alone and exit 1. Commenting was not authorized, so the
accepted limit has not been mentioned on the PR.

Proof: the seed's key examples on the merged revision and the contributed
tests. They discriminate: master is silent for `callback.jsx` and fails 13 of
them.

## Execution complete

Product advice: no change. PR #745 delivers the story's goal within its cost
bound, and no correction is needed. The accepted limit for template text that
spans lines in an unbraced body stays out of scope.

## Verification

```sh
nix develop -c python -m pytest -q test/test_extensions/testCognitiveComplexity.py test/test_languages/testTypeScriptDeclarations.py test/test_languages/testTSX.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process. Reuse the results above while the merge tree is unchanged. `pylint`
has not run on the merge yet.

## Plan review

Slice-plan refinement was not needed: one measurement, then one PR decision,
each with its own proof. The only remaining concern is the open cost premise,
which slice 1 bounds.
