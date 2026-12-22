# Keep type-only syntax in call type arguments out of TypeScript metrics

**Identity:** SEED-091#pr-845-modified-ccn

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn)
and [PR #845](https://github.com/terryyin/lizard/pull/845) at
`c0b1a8cde535bb62c65759f2a7bd3a5fb453f978`.

## Goal and scope

A generic call in a TS, TSX or Vue property value gives its function the same
CCN, cognitive complexity, nesting depth, nested structures and function list
whatever its type arguments spell out. Modified CCN stays as it is for type
members named `case` or `switch`. Then resolve #845.

Out: other positions of a generic call, single type arguments, general type
parsing, and any change to the #800 story's own examples.

## Current decisions

- Start only when master contains the
  #800 replacement at `40f0eb6b922d2ba0a408cb3836e5abd459d70a94:.planning/seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments`.
  The story records this as a blocking dependency. The maintainer chose this
  order on December 21.
- The reader that confirms a call type list for #800 also confirms the lists
  of #845. Extend that confirmation. Do not port `property_call_type_span`,
  `CallTypeArgument` or a second `tee` from the PR.
- Inside a confirmed list, reuse the marks counters already honor: the member
  name mark for keyword-named members and the non-runtime question mark for
  conditional types. Add a new mark, or a check in a shared counter, only for
  a result these cannot give, and then only one for the whole list. The PR
  needed `is_type_argument` checks in `condition_counter`, `lizardmodified`,
  `lizardnd`, `lizardns` and `cognitive_counter`.
- Land as a replacement on master that credits the contributor with a
  `Co-authored-by` trailer. Follow the
  [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, comment or close authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
- New tests go in `test/test_languages/testTypeScriptCallTypeArguments.py`
  through `FileAnalyzer.analyze_source_code`.
  `testTypeScriptAnnotationBoundaries.py`, where the PR put them, is already
  271 lines.

## Decisive premises

Observed December 21 under Nix Python 3.9 in detached worktrees of each
revision. `label` is the PR's first example, `foo` the story's `-m` example.

| Consuming operation | Result |
| --- | --- |
| `python lizard.py -Ecognitive -ENS -End --csv` on `label`, and `python lizard.py -m --csv` on `foo` with `case` and with `switch`, on master `ff09d4cc` | `label` cognitive 1, depth 0, structures 0. `foo` CCN 1 twice. |
| The same on PR head `c0b1a8cd` and on its clean merge with `ff09d4cc` | `label` cognitive 2, depth 0, structures 0. `foo` CCN 1 twice. The review's defect at `c0f98b2d` is gone. |
| The same on the #800 branch `cursor/typescript-call-type-arguments-279d` at `c1167acb` | `label` cognitive 2, depth 0, structures 0. `foo` CCN 1 twice. |
| `python -m pytest -q` on `c0b1a8cd:test/test_languages/testTypeScriptAnnotationBoundaries.py` copied into `c1167acb` | 220 passed, 12 failed: `test_generic_call_in_property_keeps_argument_decisions` for the conditional type, the template literal type and the type literal, each as ts, tsx and vue; `test_line_break_between_type_members_keeps_the_outer_conditional_open` as ts and tsx; `test_call_type_brace_keeps_the_enclosing_conditional_open`. `test_modified_ccn_ignores_call_type_members` passes. |
| The story's first key example through the CLI on `c1167acb` | An extra function `focus` on line 3, and `label` on lines 2–4 with CCN 3 and cognitive 1. The merge of the PR gives `label` cognitive 2 and no `focus`. |
| `python lizard.py -m --csv` on `foo` followed by a real `switch` function `next`, on master `ff09d4cc`, with the `is_member_name` checks in `lizardmodified.py` disabled in a scratch edit and then restored | Disabled: `foo` 0 with `case` and 2 with `switch`. Restored: 1 and 1. `next` stays 2. The guard in slice 1 discriminates. |
| `git merge-tree --write-tree c1167acb c0b1a8cd` | Conflicts in `lizard_languages/typescript.py` and `lizard_languages/typescript_states.py`. |
| Reading `call_type_argument_list` and `TypeArguments` at `c1167acb` | A list is confirmed only while every token is simple. A type literal, function type or conditional type ends the confirmation, so nothing is marked. |

**Open: the landed base.** The #800 branch is not on master, and its code
may still change before it lands. The 12 failures, the file sizes below and
the reuse of existing marks are observed or assumed on `c1167acb` only.
Slice 1 repeats the observation on master and bounds this premise.

**Open: the cost.** The PR reports +0.16% (API), +1.01% (`-Ens`), +1.17%
(`-End`) and +0.50% (CLI) against master `c725776a`. Those are the
contributor's numbers for different code. Slice 6 measures this candidate.

Sizes at `c1167acb`: `typescript_type_annotation.py` 403 lines,
`typescript_preprocess.py` 250, `typescript_type_lookahead.py` 181,
`lizardnd.py` 287, `lizardns.py` 254, `cognitive_counter.py` 253. Slice 2
owns the reorganization of the two reader files. The three extensions are
not expected edits.

## Ordered slices

### 1. Pin the PR's cases that master already gets right

Type: Structure

Status: planned

Structure: On master with #800, copy the PR's test module beside the current
tests and run it. Keep its passing cases that concern call type arguments in
`testTypeScriptCallTypeArguments.py`, including
`test_modified_ccn_ignores_call_type_members` with its real `switch`. Remove
the scratch copy. Record the failing set here. This gives slices 3 to 5 their
baseline failures and their regression guard.

This is the probe for the landed base. If the failing set differs from the 12
above, or master confirms lists another way than `c1167acb`, stop and refine
slices 2 to 5 before any product change.

Proof: `nix develop -c python -m pytest test/test_languages/testTypeScriptCallTypeArguments.py`
passes with no product change. With the modified CCN handling of type member
names disabled in a scratch edit, the `case` and `switch` cases fail. Revert
the edit.

### 2. Give type argument lists their own module

Type: Structure

Status: planned

Structure: Move `TypeArguments`, `_simple_type_token`,
`can_take_type_arguments`, `packed_type_arguments` and
`followed_by_new_statement` out of `typescript_type_annotation.py` into a
type argument module. Leave `TypeScriptTypeAnnotationStates` and
`TypeAliasContext` where they are, or split the alias context off if the file
is still over 250 lines. Move the call type list branch of `preprocess` next
to `call_type_argument_list` if slice 3 has to edit `typescript_preprocess.py`.
Keep the names that JS, TSX, Vue and Svelte readers import. This gives slice 3
one place to extend the confirmation. Recheck sizes on master first and move
only what is still over the limit or about to be.

Proof: `nix develop -c python -m pytest test/test_languages test/test_extensions`
passes before and after. Every file this slice touches is at most 250 lines.

### 3. Keep type literal members out of the function's metrics

Type: Behavior

Status: planned

Behavior: Given a property value `title || lookup<{ focus: () => void; if: boolean; for: number }, string>(options, fallback || "Untitled")`,
when Lizard analyzes the file as TS, TSX or Vue, it reports `label` on lines
1–3 with CCN 3, cognitive 2, nesting depth 0 and nested structures 0, no
function `focus`, and `after` on line 4 with CCN 2 and cognitive 1.

Confirm a list of complete types before the call in a property value, then
mark its commas as #800 does and its keyword-named members as member names.
`this.score < this.min, other > (score)` stays a comparison.

Proof: the type literal case of
`test_generic_call_in_property_keeps_argument_decisions` in the new module,
failing before the change in all three suffixes. The #800 tests in
`testCognitivePeerCommaEndsTernary.py` still pass.

### 4. Keep conditional types from counting as decisions

Type: Behavior

Status: planned

Behavior: Given the same property value with
`number extends string ? never : number` or
`` `id${number extends string ? never : number}` `` as the first type
argument, Lizard reports the same seven values for `label` and `after` as in
slice 3.

Proof: those two cases of the same test, failing before the change in all
three suffixes.

### 5. Keep the enclosing conditional open across braces and line breaks

Type: Behavior

Status: planned

Behavior: Given
`active ? lookup<() => { label: string }, string>(load, fallback ? "Yes" : "No") : ""`
as a property value, Lizard reports nesting depth 2 for `label` and 1 for the
following `after`. The same holds as TS and TSX when the type literal has two
members on separate lines without separators.

If the reader's own line and brace handling cannot give this, add the single
mark from the current decisions. Before editing `lizardnd.py`, `lizardns.py`
or `cognitive_counter.py`, record that file's cohesive split here.

Proof: `test_call_type_brace_keeps_the_enclosing_conditional_open` and
`test_line_break_between_type_members_keeps_the_outer_conditional_open`,
failing before the change. `test_multiline_call_types_keep_the_property_ternary_open`
still passes.

### 6. Show unchanged results elsewhere and an acceptable cost

Type: Behavior

Status: planned

Behavior: Given the candidate and master with #800, files in other languages
and TypeScript files without these type arguments get identical results, and
the paired 95% upper slowdown bound is below 3% for every workload.

1. Freeze two corpora before timing. JS/TS: sources from Axios, Mongoose and
   VS Code plus the story's examples. Mixed: those files plus Lizard's own
   packages and the multi-language sources under `test/`.
2. Compare API results on the mixed corpus with `cognitive`, `nd`, `ns` and
   `modified` loaded. Explain every difference by a promised correction.
3. If a new mark exists, show with a search that only the TypeScript reader
   family sets it.
4. Run 12 fresh launches each of `api`, `api --extension ns`,
   `api --extension nd` and `api --extension cognitive` on the JS/TS corpus,
   and `cli` on the mixed one, in rotation, with a new `--out` each under
   `.planning/evidence/pr-845/`.

Proof: the comparison shows no unexplained difference, and
`combine_launches.py` reports `passes` for all five comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 60
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because sibling stories use this host for timing. On a busy
host, defer the timing and keep the comparison.

## Verification and PR disposition

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After the replacement is on master and its hosted checks pass, confirm the
story's key examples through the CLI on updated master. Refresh #845. If its
head is still `c0b1a8cd`, close it with a comment that names the replacement
commit and thanks the contributor, when that action is authorized. If the
head moved, review the new commits first. Delete `.planning/evidence/pr-845/`
at wrap-up.

## Proof map

| Promise | Slice | Proof |
| --- | --- | --- |
| Type literal members add no function, decision or nesting | 3 | The type literal case in three suffixes |
| Conditional types add no decision | 4 | The two conditional cases in three suffixes |
| Braces and line breaks keep the enclosing conditional | 5 | The brace and line break tests |
| Modified CCN ignores `case` and `switch` members and counts a real `switch` | 1 | `test_modified_ccn_ignores_call_type_members` and its scratch failure |
| Other readers' results do not move | 6 | The mixed corpus comparison |
| Each workload's upper bound is below 3% | 6 | Five combined launch reports |
| #845 is resolved | Verification | The examples on master and the PR's final state |

## Plan review

Slice-plan refinement was not needed: six slices, each with one proof loop,
and three Behaviors that extend one confirmed list instead of three
recognizers. Two concerns remain and both are bounded. Slices 2 to 5 rest on
the #800 branch as observed at `c1167acb`, and slice 1 checks them against
master before any product change. Slice 5 may need a mark that the earlier
slices do not, and it names the stop for that case.
