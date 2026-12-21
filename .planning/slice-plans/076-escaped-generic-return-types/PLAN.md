# Keep functions whose type names contain braced Unicode escapes

**Identity:** SEED-091#pr-838-escaped-generic

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-838-escaped-generic)
and [PR #838](https://github.com/terryyin/lizard/pull/838) at
`1a2e0cb92b6f4151e5b24f430c0a7fcb21730f0b`.

## Goal and scope

Report the whole function, and the function after it, when a type name in a
TypeScript or TSX signature contains a braced Unicode escape, then decide
PR #838. The reported name of an escaped function or parameter is out.

## Current decisions

- The contributor's revision is the candidate. `JS_IDENTIFIER` in
  `typescript.py` reads `u{…}` after a backslash as one token, so the braces
  reach neither block nor TSX tag detection. `typescript_type_annotation.py`
  ends a completed type at a backslash on a new line, which keeps the escaped
  method after a class property. Both changes are needed, as the premises show.
- Correction, December 22: PR #811 made a leading backslash start a statement
  on master. Merged there, the PR loses a function returning `Types.` with
  `\u{43}ount` on the next line, and one of its own tests fails. In
  `typescript_type_annotation.py`, an unfinished qualified name now continues
  across a line break in every annotation, and the PR's backslash check there
  is gone because the statement rule covers it. One test is added for class
  members, which had the same gap. The candidate is `0f2c3a06`, on local branch
  `pr-838-escaped-type-names`: PR head, a merge of master `08452a54`, and the
  correction.
- The tokenizer is shared, so a braced escape counts as two tokens instead of
  five in JavaScript and JSX too. The story accepts this.
- Any correction goes to the contributor's branch, which allows maintainer
  edits, and keeps its history. If the branch cannot take the push, use a
  replacement that credits the contributor.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 21 under Nix Python 3.9.11 in exports of master `ff09d4cc`
and of merge tree `83239b98` (`git merge-tree --write-tree ff09d4cc 1a2e0cb9`,
no conflicts). The merge changes only `typescript.py`,
`typescript_type_annotation.py` and `testTypeScriptMembers.py`.

| Consuming operation | Result |
| --- | --- |
| `analyze_source_code` on the seed's first example as `.ts` and `.tsx` | The merge reports `test(x)` on lines 2–5 with CCN 2 and `after(q)` on line 6 with CCN 1, as for literal `Value<number>`. Master ends `test` on line 2 with CCN 1 and loses `after` in TSX. |
| The same call on the seed's `Validator` and class property examples | The merge gives the seed's values. Master ends `check` on line 2 with CCN 1. |
| The same call on 33 nearby inputs as `.js`, `.jsx`, `.ts` and `.tsx`: escapes in calls, object keys, members, labels, parameters, strings, templates, regular expressions, JSX text, and in type positions | Wherever the merge differs from master, either only the token count drops by three per braced escape, or the function now ends at its real last line and the next function is reported. Strings, templates and regular expressions are unchanged. |
| `python -m pytest test/test_languages/testTypeScriptMembers.py` with the PR's tests | 21 pass on the merge. On master's production code four fail, including the seed's first example. With only the tokenizer change removed the same four fail. With only the type annotation change removed, the escaped-method-after-property test fails. |
| `python -m pytest` on the merge | 4,975 passed, 6 skipped. |
| `gh pr view 838` | Open, mergeable, maintainer edits allowed, checks pass on `1a2e0cb9` with web skipped. |

**Open: the cost.** The PR reports +0.42% (API) and +0.02% (CLI) against
master `c725776a`. No measurement exists against current master, and the
tokenizer's identifier pattern now starts with a lookbehind on every token.
Slice 1 settles the cost before the PR is accepted.

## Ordered slices

### 1. Show that JavaScript and TypeScript analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the candidate merged with current master, when Lizard analyzes
JavaScript and TypeScript through the API or a mixed tree through the CLI, the
paired 95% upper slowdown bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 2 does not
start. Look first at the lookbehind alternative in `JS_IDENTIFIER`, which every
identifier now tries, and repeat the PR's tests after any change.

1. Freeze two corpora of UTF-8 files before timing. JS/TS: sources from Axios,
   Mongoose and VS Code, as the PR used. Mixed: the same files plus Lizard's
   own packages.
2. Run 12 fresh launches each of `api` on the JS/TS corpus and `cli` on the
   mixed one, in rotation, with a new `--out` each.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Result, December 22: both comparisons pass. Baseline master `08452a54`,
candidate `0f2c3a06`, Nix Python 3.9.11, 12 launches each, none replaced, on AC
power with no other Lizard benchmark running.

| Comparison | Files | Change | 95% interval |
| --- | --- | --- | --- |
| API, JS/TS | 104 | +0.63% | +0.03% to +1.23% |
| CLI, mixed | 246 | +0.28% | +0.11% to +0.44% |

The corpora are the ones PR #811 was timed on: every 8th file, per project and
suffix, of Axios `ff6f6289`, Mongoose `d98b4036` and VS Code `5752945b`, plus
Lizard's packages in the mixed one. A first series, before the correction,
compared `1a2e0cb9` merged into `bcb64b4e` with that master and also passed,
with upper bounds of 1.16% and 0.41%.

On `0f2c3a06`, 5,017 tests pass and 6 skip, `make` exits 0, and the seed's key
examples give their expected values. Over 14 nearby positions in TS and TSX,
escaped type names report the same functions as literal ones.

Condition: a quiet host on AC power with nothing else running, for 24 launches
of a minute or more. Check `uptime`, `pmset -g batt` and other Lizard sessions,
because several sibling stories need this host for timing. During planning the
load average was above 10. On a busy host, defer this slice.

### 2. Give users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: When a type name in a TypeScript or TSX signature contains a braced
Unicode escape, Lizard on master reports the whole function and the function
after it. PR #838 is merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion, checks and master. Review the whole diff
   against the current decisions.
2. Run the full checks below on the final candidate. Merge with the exact head
   SHA as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples through `analyze_file` on updated master.

Result, December 22: the developer approved the push, the merge and a comment.
PR #838 is merged as `ad8e3b02`, guarded by head `0f2c3a06`, with its hosted
checks passing. The
[comment](https://github.com/terryyin/lizard/pull/838#issuecomment-7928418001)
thanks the contributor and names the correction and the added test.

- Production code and tests on master equal `0f2c3a06`, so slice 1's timing and
  full runs stand.
- The merged revision gives the seed's values for all key examples in TS and
  TSX, and the 191 focused tests pass.

Proof: those examples on the merged revision, and the passing hosted checks on
the merged head.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testTypeScriptMembers.py test/test_languages/testTypeScript.py test/test_languages/testTSX.py test/test_languages/testJavaScript.py test/test_languages/testJSX.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: one measurement and one PR decision, each
with its own proof. The only remaining concern is the open cost premise, which
slice 1 bounds.

## Execution complete

Product advice: no change. Escaped type names now follow the same rules as
literal ones, and one rule decides whether a type ends at a line break. On the
104 Axios, Mongoose and VS Code files that were timed, merged master `ad8e3b02`
gives each of 1,463 functions the same names, lines and metrics as master
`08452a54`. Those files hold no braced escapes, so they show the absence of
regressions, and the seed's examples show the fix.
