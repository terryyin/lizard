# Gather the C-family rules in one brace counter

**Identity:** SEED-090#c-family-brace-counter

**Source:** [Selected story and examples](../../seeds/SEED-090-cognitive-brace-follow-ups.md#c-family-brace-counter),
from the SEED-088 execution retrospective.

## Goal and scope

Maintainers change the brace counter's C, C++ and Objective-C rules in one
module. Today 12 `track_ternary_arms` checks spread them over five. Scores,
names, boundaries and analysis speed stay. New scoring rules and the flags
of other language families are excluded.

## Current decisions

- Add `_CFamilyCounter(_BraceCounter)` in `lizard_ext/cognitive_c_family.py`.
  `_counter_for` in `cognitive_indent.py` chooses it for `cpp` and
  `objectivec`, as it already chooses `_GoCounter` for Go.
- Each flag check becomes a method or class attribute of the shared counter
  that `_CFamilyCounter` overrides. The shared default is today's behavior
  for the other languages.
- Move `cognitive_operator.py` into the new module and delete it. Only the C
  family uses those rules.
- Remove `track_ternary_arms` and `rvalue_refs` from `_Profile`. The same two
  languages set both, and the `&&` label rule sits inside the
  `rvalue_refs` branch.
- Call `_conditional_alternate` once, where the other languages call it now.
  The C family calls it later in `_process`, but nothing in between reads or
  changes frames for a `:`.
- Keep the digraph test in `_process` ahead of the overridden method, so
  ordinary tokens make no extra call.
- Keep the five shared statement-depth rules in `cognitive_brace.py`.
  [The completed lambda plan](https://github.com/terryyin/lizard/blob/f7bf5770d1781365dd97485fafc0787ae51d07e4/.planning/slice-plans/058-lambda-statement-bracket-depth/PLAN.md)
  made them general across brace languages.
- `cognitive_brace.py` had 241 lines at the trial revision. The trial left 246 before the lambda
  change and 235 after it, within the 250-line limit.
- Reuse: the `_GoCounter` subclass is the existing pattern for a language
  family. Names follow [ADR 0001](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed on 2026-12-16 at `c7a42c7e` in this workspace, under the Nix
Python 3.9 environment. The trial applied all the decisions above and has
been reverted.

- **Scores stay.** The trial and `c7a42c7e` gave identical names, ranges,
  CCN, token counts and cognitive scores for 38,818 functions in 5,179 local
  files. About 3,500 of those files are C, C++ or Objective-C, only 8 of them
  `.m`. The comparison used `FileAnalyzer` with the cognitive extension. With
  the lambda plan's five edits applied to both sides, the results were
  again identical.
- **Tests stay green.** `nix develop -c make` gave 4,748 passes and 6 skips,
  with no test changes and no style errors.
- **Existing tests miss three rules.** Removing each of the 14 overrides in
  turn left the cognitive, C/C++ and Objective-C tests green for four. These
  cases expose three of them. The body goes in a function with parameters
  `low` and `high`.

  | Case | Now and trial | Rule removed |
  | --- | --- | --- |
  | `.c`: `return low ? 1 : cached<:0, high ? 1 : 2:>;` (digraph bracket) | 3 | 2 |
  | `.cpp`: `return low ? Pair{0, 0} : Pair{1, high ? 2 : 3};` (comma inside braces) | 3 | 2 |
  | `.c` and `.m`: `return low ? ({ go(); high ? 1 : 2; }) : 3;` (statement inside an arm) | 3 | 2 |

  The fourth is the bracket-depth condition in `_at_statement_depth`. No
  case was found that depends on it in the C family. Keep it: the lambda
  plan makes it general.
- **Speed stays.** `paired_benchmark.py` compared the two on 350 C-family
  files with `--extension cognitive`, at a 1-minute load of 6 to 7 on 16
  cores. The API workload gave medians of 1.711 and 1.715 seconds, with a
  95% interval of [-0.31%, +0.77%]. The CLI workload was too noisy to
  decide: [-4.58%, +3.69%], then [-2.40%, +3.91%] with `--seconds 4`.

## Ordered slices

### 1. Give the C-family counter rules one home

Type: Structure

Status: done

Structure: First add the three cases above, which pass before and after the
move. Then add `_CFamilyCounter` and remove both profile fields as decided.
This directly owns the retrospective correction: one language family's rules
are spread over five shared modules.

Proof:

- The digraph case goes in `testCognitiveBracketPunctuation.py` and the
  other two in `testCognitiveTernaryComma.py`, using their `cogc` helper.
  Each scores 2 when its rule is removed.
- `nix develop -c python -m pytest test/test_extensions/testCognitive*.py test/test_languages`
  passes with no change to existing tests.
- `grep -rn "track_ternary_arms\|rvalue_refs\|cognitive_operator" lizard_ext`
  finds nothing.
- Names, ranges, CCN, token counts and cognitive scores match the starting
  revision over a local corpus of C-family and other brace-language files.
- The API workload of
  `.agents/skills/lizard-process-pr/scripts/paired_benchmark.py` with
  `--extension cognitive` on C-family files keeps its 95% upper bound below
  3%. Run it with no other heavy work of your own. The CLI workload is not
  required: it runs the same counter code and adds process startup noise.

## Verification

[AGENTS.md](../../../AGENTS.md) requires the full suite before completion:
`nix develop -c python -m pytest`, then `nix develop -c make` for the format
checks.

## Plan review

Slice-plan refinement was not needed: the work is one move with one proof
loop, and the trial applied all of it. This review identified no remaining
slice-specific concern.

## Execution

- Story Branch Mode, Tsukasa-chan (`dashboard-territory.local-lizard`).
  Checkout `/Users/terryyin/git/lizard/.worktrees/gather-c-family-ternary-arm-rules-behind-one-bra`
  on `codex/gather-c-family-ternary-arm-rules-behind-one-bra`.
  Integration checkout `/Users/terryyin/git/lizard`, target `origin/master`.
  Starting revision `b0f1b74a11358030ae07542693035e70105df996`.
  Claim `266abba6084f79cc397648a4316ccc5de43855d5` accepted on trunk
  and published to the story branch. Trunk claim CI unobserved.
- GitHub Actions `python-app.yml` (Python application), observer
  `ci-watch-execution:terryyin/lizard:codex/gather-c-family-ternary-arm-rules-behind-one-bra:codex-01a28635-c774-74b0-8af8-e8affdfa9433`
  in the execution checkout, directory `/tmp/dough-ci-501/watch-ko0EQQ`,
  session 94645, PID 94434, cell g218:7.

## Story obligations

### G1. Coordinator observed an inconclusive speed comparison
Reported: slice 1 — "The initial API measurements exceeded the planned 3% upper bound (9.42%, 6.71%, 4.94%) under variable host load."
Story clause: "cognitive analysis gets no slower"
Disposition: proved by slice 1: paired_benchmark.py API with cognitive on 350 C-family files, 30 pairs at --seconds 1.6, against b0f1b74a. The 95% interval was [-9.29%, +0.40%] after skipping redundant header dispatch and delimiter work. See integrated-speed.json in execution evidence.

### G2. Lambda statement depth has landed during slice 1
Reported: slice 1 — "The amended story at fe7485e7 makes the five statement-depth rules shared."
Story clause: "Keep them in the shared counter."
Disposition: proved by slice 1: cognitive_brace.py from the statement boundaries section onward matches fe7485e7. All cases in testCognitiveStatementDepth.py passed and the C and Objective-C statement tests observed 2 instead of 3 with same_statement disabled.

## Accepted proof

- Trunk integrated the lambda work in fe7485e7 (56cd34a9 and c6221062).
  The branch fast-forwarded to that revision before delivery. Its shared
  statement boundaries remain intact. Only the remaining 12 checks moved.
- The two test files passed before the move (66 cases). Removing the
  digraph and comma overrides individually and disabling same-statement
  cleanup in isolated copies each dropped the relevant score from 3 to 2,
  including both C and Objective-C statement expressions.
- FileAnalyzer with the cognitive extension gave byte-identical observations
  of names, long names, line ranges, CCN, token counts and cognitive scores
  for 5,760 functions in 1,755 local files at b0f1b74a, fe7485e7 and the
  final candidate. Inputs came from installed source examples and test
  snippets and included 42 Objective-C functions. The paired API benchmark
  used 350 C-family inputs with no other heavy work from this execution.
- The focused suite passed (3,916 passed, 4 skipped). The retired profile
  and module names have no matches in lizard_ext. Independent refactor
  review found no changes needed. Full pytest and make passed under Nix
  (4,775 passed, 6 skipped). The project runs Pylint in advisory mode.

## Execution complete

Product advice: No change. The C-family rules now have one owner, the public
metrics are preserved and the three previously unprotected cases have
regression tests. This fits the maintenance priority without changing
language support or the public API.

The story branch accepted implementation 752c564e7179587c0bf5fcdd9f2f4e86a6c43466.
The earlier claim is provenance. Intervening trunk work through fe7485e7
belongs to other executions. Tests through FileAnalyzer drove this change.
Existing CLI coverage checks script loading, column output and thresholds.
No existing tests were removed or rewritten. Process review recorded the
timing evidence under ODF-557 in DearDough.md.
