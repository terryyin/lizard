# End logical sequences at statement breaks in Kotlin, Swift and Scala without slowing Scala

**Identity:** SEED-091#pr-733-statement-breaks

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-733-statement-breaks)
and [PR #733](https://github.com/terryyin/lizard/pull/733) at
`f45c4e113e8d5b3ae09566b442d6477f20bd504b`.

## Goal and scope

Two statements that follow each other in Kotlin, Swift or Scala each get their
own logical sequence in cognitive complexity. The change costs less than 3%
in every measured workload. Then #733 is merged or replaced.

Out: the statement endings the PR leaves as they are (`(ready)!!`, a variable
named `match`), #750's interpolation behavior, and any new statement rule
beyond the PR's.

## Current decisions

- Take the PR's behavior and design as the December 22 review accepted them.
  Merge its head into the story branch with a merge commit, so that the
  contributor's commits reach master and GitHub records #733 as merged.
- At the start, read the PR head again. If it is not `f45c4e11`, review the
  new commits before slice 2.
- At the start, check whether master contains
  [#750](https://github.com/terryyin/lizard/pull/750).
  If it does, the merge keeps both sets of Scala tests, and
  `_counter_for` in `cognitive_indent.py` selects one Scala counter that does
  both. The story has the combined example.
- The bound is measured on the retained snippet corpus
  `~/.cache/lizard-SEED-091-merged-batch/corpus/{scala,kt,swift,go}`, built on
  December 18 from test sources, with its `corpus.sha256`. The corpora of the
  December 22 measurement were not kept. This corpus is dense in logical
  operators, so it is the harder workload for this change. The contributor's
  +0.62% is for the Scala standard library.
- The merged result has three reader hooks that end a sequence at a line
  start: `starts_new_logical_sequence` (TypeScript),
  `starts_statement_after_operand` (JavaScript family) and the PR's
  `starts_statement`. This plan does not unify them.
- Corrections after the merge are commits on the story branch. The PR's
  branch accepts maintainer pushes, but the merge already carries its history.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 24 under Nix Python 3.9. Master is `bc2ecdd5`. The
candidate is a detached worktree of `bc2ecdd5` with `f45c4e11` merged in.

| Consuming operation | Result |
| --- | --- |
| `git merge-tree --write-tree bc2ecdd5 f45c4e11`, then `git merge` in the worktree | No conflict. |
| `python -m pytest -q` on the candidate | 5406 passed, 6 skipped. |
| `FileAnalyzer(get_extensions(['cognitive'])).analyze_source_code` on the story's Scala and Swift examples | Master: 1 and 2. Candidate: 2 and 3. |
| `python -m pytest -q test/test_extensions/testCognitiveComplexity.py -k TestLogicalStatementBoundaries` with the candidate's test file checked out over master, then restored | 7 failed, 5 passed. The 5 are controls for sequences that continue: the two block comment cases, the two wrapped infix cases and the leading symbolic name. |
| `paired_benchmark.py --workload api --extension cognitive` on `corpus/scala`, master against candidate, one launch | +2.59%, 95% interval +1.26% to +3.94%, `bound-not-met`. Load average 2.3 to 3.1. A screening result only. |
| The same without `--extension` | +0.55%, +0.25% to +0.84%, `passes`. A screening result only. |
| `gh pr view 733` | Head `f45c4e11`, merge state clean, hosted checks green, maintainer can modify. |
| `wc -l` on master and on the candidate | `scala.py` 359 and 393. `cognitive_brace.py` 261 and 264. `testCognitiveComplexity.py` 2175 and 2333. `cognitive_indent.py` 154 and 200. `kotlin.py` 217 and 231. |
| `grep` for importers | `ScalaStates` and `_NameContinuation` are used only inside `scala.py`. `_new_line` is overridden in `cognitive_indent.py`. `_head_phase` and `_at_statement_depth` are called from `cognitive_expression.py`. |

**Open: the cost.** One launch cannot judge the bound. The two screening
launches suggest that the cost is in the counter and not in the Scala
reader. Slice 4 measures it with 12 launches each.

## Reorganization of oversized files

The merge edits three files that are already over 250 lines.

- `lizard_languages/scala.py`, 359 lines. It holds the reader with its
  tokenizing and line-start preprocessing, and the function state machine.
  Move `ScalaStates` and `_NameContinuation` to
  `lizard_languages/scala_states.py`, as Kotlin has `kotlin_states.py`.
  `lizard_languages/__init__.py` and `testScala.py` import only `ScalaReader`.
  Slice 1 owns this.
- `lizard_ext/cognitive_brace.py`, 261 lines. Move the statement boundary
  methods (`_new_line`, `_ends_logical_sequence`, `_statement_end` and
  `_semicolon`) to a mixin in a module of their own, beside `_BraceActions`
  and `_BraceHeads`. `_GoCounter._new_line` and the PR's counters keep
  working through inheritance. Slice 2 owns this, after the merge, because
  the PR changes `_new_line`.
- `test/test_extensions/testCognitiveComplexity.py`, 2175 lines. Move the
  PR's `TestLogicalStatementBoundaries` to
  `test/test_extensions/testCognitiveStatementBreaks.py`. Leave the rest of
  the file. Slice 2 owns this.

## Ordered slices

### 1. Give the Scala function states their own module

Type: Structure

Status: done

Structure: On the story branch, before the merge, move `ScalaStates` and
`_NameContinuation` from `scala.py` to `scala_states.py`. This leaves room
for the 34 lines the PR adds to the reader in slice 2. The PR does not touch
the moved lines, so the merge stays free of conflicts.

Proof: `nix develop -c python -m pytest test/test_languages/testScala.py test/test_languages/test_scala_multiline_strings.py test/test_extensions`
passes before and after. Both Scala modules are at most 250 lines.

Accepted: 87 Scala and 532 extension tests passed before and after. The moved
classes are byte-identical. `scala.py` has 144 lines, `scala_states.py` 223.

### 2. End a logical sequence where the next statement starts

Type: Behavior

Status: done

Behavior: Given two statements on successive lines that each hold a logical
sequence, when Lizard analyzes Kotlin, Swift or Scala with `cognitive`, each
sequence adds one point. The story's Scala example gives 2 and its Swift
example 3. A sequence that continues after the line break, through a named
infix operator or a Kotlin block comment, stays one. Go results do not move.

Merge the PR head into the story branch. Move its test class to
`testCognitiveStatementBreaks.py` and the statement boundary methods of
`cognitive_brace.py` to their mixin, as decided above.

Proof: before the merge, the 7 tests named in the premises fail and the 5
controls pass. After it,
`nix develop -c python -m pytest test/test_extensions test/test_languages`
passes, and `scala.py`, `scala_states.py`, `cognitive_brace.py`, the new
mixin module, `cognitive_indent.py` and `kotlin.py` are at most 250 lines.

Accepted: merge commit `3e65c889` without conflict. Before it 7 failed and
5 passed. After the reorganization 4598 passed and 4 skipped, the Scala
example gives 2 and the Swift example 3. The mixin is
`lizard_ext/cognitive_statements.py`, and the largest file has 231 lines.

### 3. Give Scala one counter for statement breaks and substitutions

Type: Behavior

Status: done

Behavior: Given the story's Scala example with one statement changed to
`log(s"${if (ready) 1 else 0}")`, when Lizard analyzes it with `cognitive`,
the method has 4: two sequences, the `if` and its `else`. A sequence that
continues around a string with a substitution stays one. The results of
slice 2 and of #750 stand.

#750 landed on master while slice 3 was measured. Merge master into the story
branch. Take master's `scala_states.py`, which holds this plan's slice 1 split
and #750's additions. Let `_InterpolationCounter` extend `_InfixCounter`, and
keep the infix tracking of the outer sequence through a substitution.

Proof: the combined example fails on master (3) and on slice 2 (2), and passes
after the merge. Both sets of Scala tests and
`nix develop -c python -m pytest test/test_extensions test/test_languages`
pass. `cognitive_indent.py` and the Scala modules are at most 250 lines.

Accepted: the combined example gives 4, against 3 on master and 2 on slice 2.
The infix case after a substitution failed until the tracking was restored.
4633 passed and 4 skipped, and the full suite and `make` pass on the merge.
`cognitive_indent.py` has 242 lines.

### 4. Show unchanged results elsewhere and the cost of each workload

Type: Behavior

Status: done

Behavior: Given master and the story branch, sources without a statement
break between two sequences get identical results, and the paired 95% upper
slowdown bound of each workload is below 3%.

Measured before #750 landed, `1d2afae0` against `d83635ec`, 12 launches each
in rotation, none in parallel with another benchmark:

- Kotlin with `cognitive`: +0.10%, -0.54% to +0.75%, `passes`.
- Swift with `cognitive`: +0.50%, -0.68% to +1.68%, `passes`.
- Go with `cognitive`: +0.07%, -0.76% to +0.91%, `passes`.
- Scala with `cognitive`: +0.58%, -0.39% to +1.56%, `passes`.
- Scala without extension: +0.39%, -0.12% to +0.90%, `passes`.

The four corpora, 360 files with matching checksums and 672 functions, gave
identical results. Kotlin, Swift and Go run none of the code that #750 or
slice 3 changes, so their timings stand. Scala's do not.

1. Repeat the result comparison on all four corpora, with the merged master as
   the baseline. Explain every difference by a second sequence after a
   statement break.
2. Repeat the two Scala comparisons, 12 fresh launches each in rotation,
   the merged master against the story branch.
3. Combine each with `combine_launches.py`.

Proof: no unexplained difference, and `passes` for both. If one says
`confirmed-slowdown`, refine this plan with a correction, starting from
`_InfixCounter._track_infix`. If one says `inconclusive`, decide a quieter
rerun of that whole comparison before it starts, under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: AC power, and no other benchmark or heavy load during a launch.

Accepted, `ca807654` against the merged branch: the four corpora again gave
identical results, and 12 launches each gave

- Scala with `cognitive`: +1.05%, -0.07% to +2.18%, `passes`.
- Scala without extension: +0.23%, -0.39% to +0.86%, `passes`.

Of 88 launches in both sets, four were replaced, each for a benchmark or load
recorded during it.

## Execution complete

Product advice: no change. The result matches the story and the near-future
direction, and the review found no correction to plan.

## Verification and PR disposition

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After master has the merge and its hosted checks pass, confirm both key
examples through the CLI on updated master, and confirm that #733 shows as
merged. If GitHub left it open, close it with a comment that names the merge
commit, when that action is authorized. Delete `.planning/evidence/pr-733/` at
wrap-up.

## Proof map

| Promise | Slice | Proof |
| --- | --- | --- |
| Two statements give two sequences in Kotlin, Swift and Scala | 2 | The 7 tests that fail on master, and both key examples |
| A continued sequence stays one | 2 | The 5 controls |
| Scala counts breaks and substitutions together | 3 | The combined example, and both sets of Scala tests |
| Go and sources without such breaks keep their results | 4 | The result comparison on four corpora |
| Each of the five workloads has an upper bound below 3% | 4 | Five combined launch reports |
| #733 is merged or replaced | Verification | The PR's final state and the examples on master |

## Plan review

Slice-plan refinement was not needed: four slices, each with one proof loop.
During execution #750 landed, so slice 3 became the combined counter. The
former slice 4 was dropped: no workload was slowed.
