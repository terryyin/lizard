# Keep escaped class members while class fields continue

**Identity:** SEED-091#pr-811-escaped-members

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-811-escaped-members)
and [PR #811](https://github.com/terryyin/lizard/pull/811) at
`5379d5fe1d289b503355c99aa25406540c2139d4`.

## Goal and scope

Report the callbacks of a class field that continues on the next line, keep
the escaped method after a field without a semicolon, then decide PR #811.
The reported name of an escaped method and lines that start with `*` or `in`
after such a field are out.

## Current decisions

- The contributor's revision is the candidate. It ends a class field through
  the existing `starts_statement` rule in `javascript_expression.py` and adds
  the backslash to `_STATEMENT_STARTS`. No second rule is needed.
- Add the one missing test to the contributor's branch, which allows
  maintainer edits, and keep its history. If the branch cannot take the push,
  use a replacement that credits the contributor.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 21 under Nix Python 3.9.11 in exports of master `e98844e7`
and of merge tree `63d4e19b` (`git merge-tree --write-tree e98844e7 5379d5fe`,
no conflicts). The merge changes only `javascript_expression.py`,
`typescript_states.py` and `testJavaScriptClassFields.py`.

| Consuming operation | Result |
| --- | --- |
| `analyze_source_code` on the seed's four key examples as `.js`, `.jsx`, `.ts` and `.tsx` (the `Chart` class as `.ts` and `.tsx`) | The merge gives the seed's values. Master reports no continued callback, and in the arrow-field example it reports `a` on lines 2–3 with CCN 3 and no escaped method. |
| `python lizard.py -C1 -w` on the first example with each extension | The merge warns about line 3 in all four. |
| The same API call on 35 nearby class members and fields, all four extensions | The merge differs from master only by the continued callbacks, the arrow-field example and two inputs: `*gen(x) {}` and `in(x) {}` on the line after `a = 0` are no longer methods. Node 24.21.0 rejects both with `SyntaxError`. |
| `python -m pytest test/test_languages/testJavaScriptClassFields.py` with the PR's tests | 10 pass on the merge. On master's production code the two continued-callback tests fail. With the backslash removed from `_STATEMENT_STARTS` in the merge, the escaped-method test fails. |
| `python -m pytest` on the merge | 4,958 passed, 6 skipped. |
| `gh pr view 811` | Open, mergeable, maintainer edits allowed, checks pass with web skipped. |

**Open: the cost.** The PR reports −0.19% (API) and +0.17% (CLI) against
master `c725776a`. No measurement exists against current master. Slice 2
settles the cost before the PR is accepted.

## Ordered slices

### 1. Prove the escaped method after an arrow field

Type: Behavior

Status: done

Behavior: Given a class whose field `a = (v) => v || 1` has no semicolon and
is followed by a method with an escaped name, when Lizard analyzes it as JS,
JSX, TS or TSX, it reports `a` on line 2 with CCN 2 and the escaped method on
line 3 with CCN 2.

Proof: a new test beside the PR's escaped-method test in
`testJavaScriptClassFields.py`. It discriminates, because master reports `a`
on lines 2–3 with CCN 3. The PR's three tests cover the other key examples.

Result, December 21: local commit `d3c5435b` on the PR head `5379d5fe` adds
the test. It was pushed to the contributor's branch after the developer's go-ahead.

- The test passes on that commit. Master `ff09d4cc` fails it, with `a` on
  lines 2–3, CCN 3 and no escaped method.
- Merge tree `0ec0713c` (`d3c5435b` into `ff09d4cc`) gives the seed's values
  for all four key examples and extensions, and `-C1 -w` warns about line 3.
- On that merge `python -m pytest` gives 4,974 passed and 6 skipped, and
  `make` exits 0.

### 2. Show that JavaScript and TypeScript analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the candidate merged with current master, when Lizard analyzes
JavaScript and TypeScript through the API or a mixed tree through the CLI, the
paired 95% upper slowdown bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 3 does not
start. Look first at the statement-end condition in `_state_global`, which now
calls `starts_statement` inside a class field, and repeat slice 1's proof and
the PR's tests after any change.

1. Freeze two corpora of UTF-8 files before timing. JS/TS: sources from Axios,
   Mongoose and VS Code, as the PR used. Mixed: the same files plus Lizard's
   own packages.
2. Run 12 fresh launches each of `api` on the JS/TS corpus and `cli` on the
   mixed one, in rotation, with a new `--out` each.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 24 launches
of a minute or more. Check `uptime`, `pmset -g batt` and other Lizard sessions,
because several sibling stories need this host for timing. On a busy host,
defer this slice.

Result, December 22: both comparisons pass. Baseline master `ff09d4cc`,
candidate merge tree `f22c3e59` (`5379d5fe` into it), Nix Python 3.9.11, 12
launches each, on AC power with no other Lizard benchmark running. One CLI
launch was replaced under the rule written before the first launch.

| Comparison | Files | Change | 95% interval |
| --- | --- | --- | --- |
| API, JS/TS | 104 | −0.47% | −1.04% to +0.11% |
| CLI, mixed | 246 | −0.28% | −1.11% to +0.56% |

The JS/TS corpus is every 8th file, per project and suffix, of Axios
`ff6f6289`, Mongoose `d98b4036` and VS Code `5752945b`, so that one pass fits
the runner's 1.2-second batch.

### 3. Give users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: When a class field continues on the next line, Lizard on master
reports its callbacks and still reports an escaped method after a field.
PR #811 is merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion, checks and master. Review the whole diff
   against the current decisions.
2. Run the full checks below on the final candidate. Merge with the exact head
   SHA as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: those examples on the merged revision, and the passing hosted checks on
the merged head.

Result, December 22: the developer approved the push, the merge and a comment.
PR #811 is merged as `18e672c4`, guarded by head `d3c5435b`, with its hosted
checks passing. The
[comment](https://github.com/terryyin/lizard/pull/811#issuecomment-7921795317)
thanks the contributor and names the added test.

- Master had moved to `c16a4aaf`, which includes PR #745's change to the
  JavaScript and TypeScript reader. On the new merge tree `60e183a8`, 5,011
  tests pass and 6 skip, and `make` exits 0. The merge commit has this tree.
- The merged revision gives the seed's values for all four key examples and
  extensions.
- Slice 2 was not timed again. The PR's production change is the same two
  edits, and PR #745 leaves the statement-end condition alone.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testJavaScriptClassFields.py test/test_languages/testJavaScript.py test/test_languages/testTypeScript.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: one added proof, one measurement and one
PR decision, each with its own proof. The only remaining concern is the open
cost premise, which slice 2 bounds.

## Execution complete

Product advice: no change. The end of a class field now has one rule,
`starts_statement`, which also decides when other statements end. On all 821
Axios, Mongoose and VS Code files, merged master `18e672c4` gives each of
13,011 functions the same name, lines, NLOC, tokens, CCN and parameters as
master `c16a4aaf`. Those projects end their fields with semicolons, so they
show the absence of regressions, and the seed's examples show the fix.
