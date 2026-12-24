# Keep type-only syntax in call type arguments out of TypeScript metrics

**Identity:** SEED-091#pr-845-modified-ccn

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn)
and [PR #845](https://github.com/terryyin/lizard/pull/845) at
`965ac2616f43d5edffccc46f7041c5dcaa10d89b`. The plan was first written
against `c0b1a8cde535bb62c65759f2a7bd3a5fb453f978`.

## Goal and scope

A generic call in a TS, TSX or Vue property value gives its function the same
CCN, cognitive complexity, nesting depth, nested structures and function list
whatever its type arguments spell out. Modified CCN stays as it is for type
members named `case` or `switch`. Then resolve #845.

Out: other positions of a generic call, single type arguments, general type
parsing, and any change to the #800 story's own examples.

## Current decisions

- **Changed December 24 by the developer: land the PR's own code by a
  merge.** The story first asked for a replacement, because the PR had its
  own lookahead and conflicted with #800. On December 22 the contributor
  rebuilt it on the landed #800 reader. It now extends the #800
  confirmation, has no second recognizer and uses one mark,
  `CallTypeArgument`, for the whole list.
- Take the PR's commits onto the story branch by a merge, so the
  contributor's history lands and GitHub marks #845 merged when the branch
  reaches master. Do not rebase or squash the merge.
- Corrections go in separate commits after the merge. A comment on #845
  needs the developer's authorization.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
- The merge edits files that are over 250 lines or puts them over: slices 3
  and 4 own their reorganization, before anything is timed.

## Decisive premises

Observed December 24 under Nix Python 3.9. Master means `fac94bb2`, which
contains the #800 replacement and is the PR head's merge base with master.

| Consuming operation | Result |
| --- | --- |
| `python -m pytest -q` on `c0b1a8cd:test/test_languages/testTypeScriptAnnotationBoundaries.py`, copied into the story branch before the merge | 220 passed, 12 failed: the same 12 as on the #800 branch when the plan was written. The landed base behaves as assumed. |
| The same on `965ac261:test/test_languages/testTypeScriptCallTypeArguments.py` | 19 passed, 30 failed. |
| `python -m pytest -q` on the whole tree of `965ac261` | 5443 passed, 6 skipped. |
| `FileAnalyzer` with `nd`, `ns` and `cognitive` on the story's key examples in ts, tsx and vue, on `965ac261` | Every promised value. With `modified`, `foo` 1 for `case` and `switch` and `next` 2. |
| The same on 7 comparisons with `<` and `>` in property values, on master and `965ac261` | Equal in ts, tsx and vue. |
| `git merge-tree --write-tree` of the story branch and `965ac261` | No conflict. |
| `gh pr view 845` | Open, mergeable, maintainer edits allowed, checks pass with web skipped. |

**Open: the cost.** The PR reports upper bounds of +1.70% (API), +0.67%
(`-Ecognitive`), +1.94% (`-End`) and +0.67% (`-Ens`) for `99ebfdfc` against
master `dcb52b0c` on Python 3.13, and no CLI number. Slice 6 measures this
candidate.

Sizes at `965ac261`: `typescript_type_annotation.py` 469 lines,
`javascript_statements.py` 277, `javascript_objects.py` 271,
`typescript_preprocess.py` 263, `cognitive_brace.py` 263,
`typescript_states.py` 251. All but `typescript_states.py` (249) were
already over 250 on master.

## Ordered slices

### 1. Confirm the landed base and choose the route

Type: Structure

Status: done

Structure: Run the PR's tests on the landed #800 reader, review the moved PR
head against the story, and settle how its behavior reaches master. This
enables slice 2.

Proof: the premise rows above and the developer's decision of December 24.

### 2. Keep type-only syntax in call type arguments out of the metrics

Type: Behavior

Status: done

Behavior: Given the story branch with the PR head merged in, when Lizard
analyzes a property value whose generic call has a type literal, a
conditional type, a template literal type or a function type among several
type arguments, the function has the CCN, cognitive complexity, nesting
depth, nested structures and neighbors the story's key examples state, in
TS, TSX and Vue. Modified CCN ignores members named `case` and `switch`.

1. Refresh the PR head. If it moved, review the new commits first. Merge it
   into the story branch with a merge commit.
2. Read the production change against the story's scope: comparisons stay
   comparisons, plain lists behave as #800 left them, and only the
   TypeScript reader family creates the mark. Return a defect as a finding
   and correct it in a separate commit.

Proof: `nix develop -c python -m pytest test/test_languages/testTypeScriptCallTypeArguments.py`
passes on the merged tree and has the 30 failures above without the merge,
then the full suite. The merge commit keeps the PR head as its second parent.

Accepted December 24 on merge `afca855e`: 49 passed in the new module, and
the full suite gave 5443 passed, 6 skipped. The review compared 31 more
sources with master in ts, tsx, vue and js: comparisons, generic methods and
spreads beside a comparison keep master's values, js does not move, and only
`typescript_type_lookahead.py` creates the mark. No correction was needed.
The independent refactor pass runs once over the merged change and slices 3
and 4, before slice 5, because those two slices are its known size findings.

### 3. Give type aliases and type argument lists their own modules

Type: Structure

Status: done

Structure: Split `typescript_type_annotation.py` along its concepts: the
annotation states stay, the alias classes and the type argument list code
each get a module. Bring `typescript_preprocess.py` and
`typescript_states.py` to at most 250 lines by moving call type list code
next to `confirmed_call_type_list`. Keep the names that JS, TSX, Vue and
Svelte readers import, and add no work per ordinary token. This is the
size correction the merge owes, before slice 6 measures the result.

Proof: `nix develop -c python -m pytest test/test_languages test/test_extensions`
passes before and after. Every TypeScript file the story touches is at most
250 lines.

Accepted December 24: 5443 passed, 6 skipped, and equal function records and
marked tokens against `82ff5aeb` in 7192 analyses of the tests' sources and
43008 generated call type lists. The largest of the files is
`typescript_preprocess.py` with 242 lines. `typescript_declarations.py` (265)
needed a new import and went to 220 with its alias handling moved out.

### 4. Bring the shared files the merge edits under the size limit

Type: Structure

Status: done

Structure: Move one cohesive concept out of each of `cognitive_brace.py`,
`javascript_objects.py` and `javascript_statements.py`, so that each is at
most 250 lines. The loops that pass every token keep their shape and cost.

Proof: the same command passes before and after, and the three files are at
most 250 lines.

Accepted December 24: body endings left `cognitive_brace.py` (186 lines),
the entry of object and class braces left `javascript_objects.py` (188), and
expression ending left `javascript_statements.py` (242). The independent
refactor pass over the merge and both splits then folded three copies of the
type list marking into one. 5443 passed, 6 skipped on the result.

### 5. Show unchanged results elsewhere

Type: Behavior

Status: done

Behavior: Given the candidate and master, files in other languages and
TypeScript files without these type arguments get identical results.

1. Freeze two corpora. JS/TS: sources from Axios, Mongoose and VS Code plus
   the story's examples. Mixed: those files plus Lizard's own packages and
   the multi-language sources under `test/`.
2. Compare API results on the mixed corpus with `cognitive`, `nd`, `ns` and
   `modified` loaded. Explain every difference by a promised correction.
3. Show with a search that only the TypeScript reader family sets the mark.

Proof: the comparison summary and the list of differing functions, kept as
local evidence.

Accepted December 24 on the slice 4 tree against `fac94bb2`, whose production
code is current master's. The comparison ran on more than the mixed corpus:
all JS/TS sources of Axios 1.7.9 and Mongoose 8.9.5, the `base`, `editor` and
`platform` sources of VS Code 1.96.0, Lizard's packages, 2110 sources in 26
file types from the tests, and the story's examples. Of 4720 files and about
54,900 functions, 10 files differ: the 8 story examples and 2 of the tests'
TypeScript sources, all with a type literal, conditional type or function
type among a property call's type arguments, and all at the promised values.
No Axios, Mongoose or VS Code file moves. Only
`typescript_type_lookahead.py` sets the mark.

### 6. Show that the analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the slice 5 candidate and master, the paired 95% upper
slowdown bound is strictly below 3% for every workload.

Run 12 fresh launches each of `api`, `api --extension ns`,
`api --extension nd` and `api --extension cognitive` on the JS/TS corpus,
and `cli` on the mixed one, in rotation, with a new `--out` each under
`.planning/evidence/pr-845/`. Write the comparisons, trees and replacement
rule down before the first launch.

Proof: `combine_launches.py` reports `passes` for all five comparisons under
the [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).
If a bound is not met, stop and report before landing.

Condition: a quiet host on AC power with nothing else running, for 60
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because sibling stories use this host for timing. On a busy
host, defer the timing.

Accepted December 24 for `36f99a89` against `fac94bb2`, on Python 3.9:

- API: -0.06%, 95% interval [-0.93%, 0.82%]
- API with `ns`: 0.75% [-0.42%, 1.93%]
- API with `nd`: 0.54% [-0.14%, 1.23%]
- API with `cognitive`: 0.61% [-0.17%, 1.39%]
- CLI: 0.16% [-0.69%, 1.01%]

The first 60 launches also pass all five, with upper bounds from 0.79% to
2.54%. Sibling sessions worked on the same host, so 14 of them were replaced
once, passing or not. Of these, 13 met the replacement rule written before the
first launch. `cli-03` had started at load 12.7, over the limit of 5 written
there, which the rule did not name as a reason. The replacement `nd-06`
overlapped again and was kept; `nd` passes with either.

Master gained the stories of #750 and #733 before landing. The merge keeps
master's `cognitive_statements.py`, which had already brought
`cognitive_brace.py` under the limit, and drops slice 4's
`cognitive_body_endings.py`. On the merged tree 5491 passed, 6 skipped,
`make` passes, and the slice 5 comparison against master `dcffc49a` gives the
same 10 files. The timing stands: what this story adds to the loops is
unchanged, and master's additions run only for Scala, Kotlin and Swift.

## Execution complete

Product advice: no change. The result matches the story and the maintenance
direction. A generic call outside a property value, such as
`return g<{ focus: () => void }, T>(x)`, still lists `focus` as a function, as
it did before this story. The story excludes that position, and no user has
reported it.

## Verification and PR disposition

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After the branch is on master and its hosted checks pass, confirm that GitHub
shows #845 merged and the story's key examples hold through the CLI on
updated master. Landing is Story Wrap Up's. Delete
`.planning/evidence/pr-845/` at wrap-up.

## Story obligations

### G1. Calls inside parentheses, call arguments or arrays of a property value
Reported: slice 2 — "found in review: `{ a: use(g<{ focus: () => void }, T>(o)) }` still lists `focus`, as on master and on the PR's earlier head"
Story clause: "Other positions of a generic call, single type arguments and general type parsing are not promised here."
Disposition: excluded "Other positions of a generic call, single type arguments and general type parsing are not promised here."

## Proof map

| Promise | Slice | Proof |
| --- | --- | --- |
| Type literal members add no function, decision or nesting | 2 | The type literal case in three suffixes |
| Conditional types add no decision | 2 | The two conditional cases in three suffixes |
| Braces and line breaks keep the enclosing conditional | 2 | `test_function_type_keeps_the_outer_conditional_open` |
| Modified CCN ignores `case` and `switch` members and counts a real `switch` | 2 | `test_modified_ccn_ignores_call_type_members` |
| The reorganization changes no result | 3, 4 | The language and extension suites, then slice 5 |
| Other readers' results do not move | 5 | The mixed corpus comparison |
| Each workload's upper bound is below 3% | 6 | Five combined launch reports |
| #845 is resolved | Verification | The examples on master and the PR's final state |

## Plan review

Replanned December 24 for the remaining work after the developer chose the
PR's code. Slice-plan refinement was not needed: one adoption, two size
corrections the adoption owes, and two measurements. One concern remains,
the cost, and slice 6 bounds it before landing.
