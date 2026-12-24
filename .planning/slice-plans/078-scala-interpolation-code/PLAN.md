# Count Scala code inside string interpolation

**Identity:** SEED-091#pr-750-scala-interpolation

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-750-scala-interpolation)
and [PR #750](https://github.com/terryyin/lizard/pull/750) at
`80eefcf38310fca8a561d20ef8237c4faa8e98f4`.

## Goal and scope

Code inside `${...}` of a Scala interpolated string counts in the method that
holds the string: CCN, tokens, cognitive complexity, nesting depth and nested
structures. Text stays text, and the statement, the `else if` arm and the
following methods keep their boundaries. Then resolve #750.

Out: Kotlin, which has the same gap. A `*/` inside a string that closes a
malformed comment, as on master.

## Current decisions

- The candidate is the contributor's branch merged with master. It is not a
  rewrite. The merge is clean and green, and the examples hold on it (see the
  premises). Corrections go on top as separate commits.
- Keep the PR's model: the tokenizer splits the string and marks the two
  braces of a substitution, and `cognitive`, `nd` and `ns` each suspend their
  own statement state between the marks. Plain `(` and `)` tokens with no
  extension change were tried on December 24. They give the key examples for
  CCN, cognitive and nesting depth, but wrong nested structures (`nested` 7
  for 2) and six failing PR tests on `else` arms and line breaks. So each
  extension needs to see the marks.
- Two parts of the PR exist only for speed. The tokenizer writes
  `reader.interpolation_braces` at each call, so that files without a
  substitution take the old counters. `tokens_in_span` in `token_pattern.py`
  returns a `map` for callers without macros. Slice 3 removes both, and slice
  5 restores one only when a bound needs it. The Scala separator patterns
  stay, because their tests name the operators they keep.
- [#733](../../seeds/SEED-091-deferred-pr-corrections.md#pr-733-statement-breaks)
  is in execution on its own branch. Its Scala counter was not on master at
  slice 1, nor at `fff629c4` after slice 5's timing. So slice 4, which would
  have joined the two counters, was removed without being executed. #733's
  story keeps the duty: whichever lands second gives Scala one counter that
  does both. The combined example is #733's Scala example with one of its
  statements changed to `log(s"${if (ready) 1 else 0}")`, which has
  cognitive 4.
- Land so that GitHub shows #750 as merged: keep the contributor's commits in
  the history that reaches master. If the landing path cannot keep them, land
  a replacement that credits the contributor with a `Co-authored-by` trailer.
  Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, comment or close authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
- New story examples go in a new
  `test/test_languages/testScalaInterpolation.py` through
  `analyze_file.analyze_source_code`. `testScala.py` is 1126 lines on master
  and the PR adds 331 more. Slice 2 moves the PR's interpolation tests there.

## Reorganization of oversized files

- `lizard_languages/scala.py`: 359 lines before the merge, 470 after it. The
  source tokenizing (string parts, brace marks, nested comments and their
  patterns) goes to `lizard_languages/scala_tokens.py`. `ScalaStates` and
  `_NameContinuation` go to `lizard_languages/scala_states.py`, the module
  and content that #733's branch already uses, so that the later merge
  differs only where #750 changed the states. Slice 1's refactoring owns
  both.
- `lizard_ext/lizardns.py`, 239 to 259, and
  `lizard_ext/nesting_depth_context.py`, 256 to 257. Slice 3 owns bringing
  each to 250 or fewer along one concept.
- `test/test_languages/testScala.py`: slice 2 owns moving the PR's tests out.
  The 1126 lines it had on master stay, with the PR's other tests.

## Decisive premises

Observed December 24, 2026 under Nix Python on master `1c6d94ff` and on
`git merge-tree --write-tree origin/master 80eefcf3`, tree `9f2949f1`,
extracted outside the checkout. Columns are CCN, cognitive, depth, structures
from `python lizard.py -Ecognitive -End -Ens`.

| Consuming operation | Result |
| --- | --- |
| `git merge-tree --write-tree origin/master refs/pr/750` | A tree with no conflict. |
| `python -m pytest -q` in the merged tree | 5420 passed, 6 skipped. |
| The CLI on the story's first example, master | `label` 1, 0, 0, 0 with 16 tokens. `next` 1. |
| The same, merged tree | `label` 2, 2, 1, 1 with 22 tokens. `next` 1, 0, 0, 0. |
| The CLI on `raw`, `nested`, `plain`, `simple`, master | CCN 1, 2, 1, 1. |
| The same, merged tree | CCN 3, 3, 1, 1. `nested` has cognitive 5, depth 2, structures 2. |
| The CLI on `arms` and `after`, master with `-End` | `arms` CCN 3, depth 1. `after` 1. |
| The same, merged tree | `arms` CCN 4, cognitive 6, depth 2. `after` 1, 0, 0. |
| The merged tree's `testScala.py` and `test_scala_multiline_strings.py` run on master's code | 101 passed, 12 failed. All 12 concern interpolation. One is a `RecursionError` on a deep nesting, which master skips with a message. |
| The merged tree with master's `lizard_ext/` and `token_pattern.py`, and `(` `)` as the marks | Key examples keep CCN, cognitive and depth. Structures: `fmt` 3, `nested` 7, `block` 8, `arms` 5. Six PR tests fail. |
| `gh pr view 750` | Open, `maintainerCanModify` true, hosted checks green, no comments or reviews. |

**The cost, before slice 5.** The PR reports -0.56% to -3.02% on a 60-file Scala
library against master `aec7743f`. Those are the contributor's figures, for
code with both speed-only parts. Slice 5 has our own measurement.

## Ordered slices

### 1. Count substitution code in the method that holds the string

Type: Behavior

Status: done

Behavior: Given the story's four key examples, when Lizard analyzes them as
Scala, `label`, `raw`, `nested` and `arms` have CCN 2, 3, 3 and 4, `plain`
and `simple` keep 1, `label` has cognitive 2, depth 1 and structures 1,
`arms` has depth 2, and `next` and `after` keep CCN 1.

Refresh #750 first. If its head is not `80eefcf3`, read the new commits and
repeat the first two premise rows before going on. Merge the head into the
story branch. Read the commits after `0e56d690` that no review covered:
`5a5ba582`, `c1248b7f`, `bee52dd7`, `a8b9673b` and `80eefcf3`. A defect with a
reproducer stops this slice and refines the plan. Check whether master has
#733's Scala counter and record the answer for slice 4.

Proof: `nix develop -c python -m pytest test/test_languages/testScalaInterpolation.py`
holds the four examples. They fail on master, apart from the `plain` and
`simple` controls, and pass after the merge.
`nix develop -c python -m pytest test/test_languages test/test_extensions`
passes.

Learnings: #750's head was still `80eefcf3`, and it is merged with its history
kept. The review of the five commits found one regression. An unclosed `"""`,
which is also valid XML text, took the rest of the file as string text and hid
the methods after it. Slice 1 corrects it: without a closing triple quote
ahead, the text ends at the next quote or line break. In 2080 generated
snippets the method names, lines and CCN match the same code outside a string.

### 2. Gather the interpolation tests in one module

Type: Structure

Status: done

Structure: Move the tests the PR added to `testScala.py` and
`test_scala_multiline_strings.py` that concern interpolation into
`testScalaInterpolation.py`, with the helpers they need. Tests for nested
comments, separators and operator names stay. This removes a 1457-line test
file before slices 3 and 4 edit against it.

Proof: `testScala.py`, `test_scala_multiline_strings.py` and
`testScalaInterpolation.py` together collect the same number of tests before
and after, and all pass.

Learnings: 18 tests moved, and the same 120 tests are collected and pass. The
nesting metrics have their own `testScalaInterpolationNesting.py`, and
`scala_helpers.py` holds the shared helpers. `testScala.py` has 1199 lines,
because the PR's comment, separator and macro quote tests stay there.

### 3. Remove the two speed-only parts

Type: Structure

Status: done

Structure: Make `interpolation_braces` a fixed attribute of `ScalaReader`.
Remove the `reader=` argument of `generate_tokens`, the `partial` in
`__init__` and the write to the reader. Restore `tokens_in_span` to master's
form. Keep the test that a custom tokenizer and configured states still work.
If the extensions then choose a slower path for every Scala file, that is the
cost slice 5 measures. Bring `lizardns.py` and `nesting_depth_context.py` to 250
lines or fewer, as the reorganization section says. This leaves the tokenizer with no effect on its
reader, and other readers' token streams as on master.

Proof: `nix develop -c python -m pytest test/test_languages test/test_extensions`
passes. `git diff origin/master -- lizard_languages/token_pattern.py` is
empty.

Learnings: on the 75 corpus files every function's metrics are the same as
before the change, plain and with `cognitive`, `nd` and `ns`. The class
patching helpers are now in `lizard_ext/context_patching.py`, and the
suspended scopes of a substitution are in `structure_scopes.py`.

### 5. Show an acceptable cost

Type: Behavior

Status: done

Behavior: Given the candidate and current master, the paired 95% upper
slowdown bound is below 3% for Scala through the API, plain and with
`cognitive`, `nd` and `ns`.

1. Freeze a corpus before timing: at least 60 Scala files from one pinned
   public revision, some with substitutions and some without. Record the
   source, revision and hash under `.planning/evidence/pr-750/`.
2. Run 12 fresh launches each of `api`, `api --extension cognitive`,
   `api --extension nd` and `api --extension ns`, in rotation, with a new
   `--out` each.
3. If a bound fails, restore one speed-only part from slice 3, the reader's
   fast path first, with a test that fixes its behavior, and measure the
   failing comparison again with 12 new launches. If `tokens_in_span` comes
   back, compare API results on a corpus of Lua, TSX, JSX and Vue files with
   master, and add `api` on that corpus to the comparisons.

Proof: `combine_launches.py` reports `passes` for each comparison under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 48
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because sibling stories time on this host. On a busy host,
defer the timing and continue with the rest.

Learnings: every bound passes and no speed-only part came back. Baseline
master `98ab5404`, candidate `52dc5902`, 75 files of sbt v1.10.7
(`3529e202`), 25 of them with substitutions, 12 launches each, all kept.

| API workload | Change | 95% interval |
| --- | --- | --- |
| plain | -5.05% | -5.52% to -4.58% |
| `cognitive` | +1.37% | +0.02% to +2.74% |
| `nd` | -4.17% | -4.93% to -3.40% |
| `ns` | -3.60% | -4.48% to -2.72% |

The `cognitive` bound is near the limit. One launch gave +7.56% and stays in.

## Execution complete

Product advice: no change. On the 75 corpus files, master and the result
differ in three places, and master was wrong in each: a missed `if` in
`printDepScopes`, the word "for" in a string counted as a loop in
`settings`, and `validateCommands` running to line 1181 instead of 214.
Kotlin has the same gap in its string templates. It is outside this story,
and whether to queue it is the developer's choice.

## Story obligations

### G1. An unbalanced brace in a substitution hides its method
Reported: slice 1 — "An unbalanced `{` inside a substitution hides the method that holds it."
Story clause: "The enclosing statement, an `else if` arm that holds the string, and the methods after it keep their boundaries and metrics."
Disposition: no user cost "Scala users get the decisions inside `${...}` counted in the method that holds the string.": a substitution with an unbalanced brace does not compile, and the same brace in code outside a string hides the method on master too.

## Verification and PR disposition

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After the work is on master and its hosted checks pass, confirm the story's
key examples through the CLI on updated master. Refresh #750. If GitHub does
not show it as merged, close it with a comment that names the landing commit
and thanks the contributor, when that action is authorized. Delete
`.planning/evidence/pr-750/` at wrap-up.

## Proof map

| Promise | Slice | Proof |
| --- | --- | --- |
| Substitution code counts for CCN, tokens, cognitive, depth and structures | 1 | The `label`, `raw` and `nested` examples |
| Text, `$name` and plain strings add no decision | 1 | The `plain` and `simple` controls |
| The `else if` arm and following methods keep their boundaries | 1 | The `arms` example with `after` |
| Other readers' token streams do not move | 3 | The empty diff of `token_pattern.py`, or slice 5's comparison if it returns |
| Each Scala workload's upper bound is below 3% | 5 | Four combined launch reports |
| #750 is resolved | Verification | The examples on master and the PR's final state |

## Plan review

Slice-plan refinement was not needed: five slices, each with one proof loop,
on a candidate that already passes. Two concerns remain and both are bounded.
The cost is unmeasured, and slice 5 measures it with a named fallback. #733
may land first, and slice 1 checks for it before slice 4 is needed.
