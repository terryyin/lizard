# Finish lambda statements at their bracket depth

**Identity:** SEED-090#lambda-argument-statement-depth

**Source:** [Selected story and examples](../../seeds/SEED-090-cognitive-brace-follow-ups.md#lambda-argument-statement-depth)

## Goal and scope

Score each `if` in a lambda body by its real nesting when the lambda is a
call argument in Java and C#. One rule serves every brace language: a
braceless body or ternary ends only at a boundary of its own bracket depth.
The developer included the resulting JavaScript, TypeScript and JSX ternary
corrections on 2026-12-16. Function boundaries, CCN and other scores stay.

Excluded: newline statement ends inside brackets, commas between object
properties in a ternary arm, and the `track_ternary_arms` checks this plan
does not name (SEED-090#c-family-brace-counter).

## Current decisions

- Reuse the C-family rule in `lizard_ext/cognitive_brace.py` by dropping its
  flag condition at five places. Add no flag, profile field or language
  exception. Keep `track_ternary_arms` for its other checks.
- Slice 1 changes `_at_statement_depth`, `_statement_end`, `_semicolon` and
  the `closed_control_body` condition in `_block_closed` together. Changing
  only `_at_statement_depth` and `_semicolon` breaks correct scores: the C#
  delegate control below drops to 2, and a real TSX component from 9 to 6
  where 8 is correct.
- Slice 2 changes the ternary condition in `_block_closed`.
- Put the cases in a new `test/test_extensions/testCognitiveStatementDepth.py`
  with the `analyze` helper from `testCognitiveComplexity.py`. That file has
  1,743 lines, so leave it alone. `cognitive_brace.py` has 241 lines and
  shrinks.
- Metric names follow [ADR 0001](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
- Archive release 1.19.0 intact in `docs/changelog-archive.md` with slice 1.
  This keeps the 264-line changelog within 250 lines while preserving the
  first release heading that `setup.py` reads.

## Decisive premises

Observed on 2026-12-16 at `f9620b19` in this workspace, under the Nix
Python 3.9 environment, with `FileAnalyzer(get_extensions([LizardExtension()]))`
from `lizard_ext.lizardcognitive` and real file suffixes. The scratch edit
made the five changes above and has been reverted.

| Cognitive complexity | Before | Slice 1 | Both slices |
| --- | --- | --- | --- |
| Java and C# lambda argument with two braceless `if`s | 5 | 4 | 4 |
| The same with `if (low) for (...) { go(x); } if (high) return 2;` (`foreach` in C#) | 8 | 7 | 7 |
| Java `if (x) pick(<the lambda>); if (y) return 3; return 0;` | 9 | 8 | 8 |
| Java lambda with `if (low) if (high) return 2; return 0;` | 5 | 5 | 5 |
| C# `return a ? Pick(delegate { Go(); return 0; }) : b ? 1 : 2;` | 3 | 3 | 3 |
| TSX `return (<g a={x ? 1 : 2}><h b={y ? 1 : 2} /></g>);` | 3 | 2 | 2 |
| TSX `return (<g>{x ? (<b a={y ? 1 : 2}>{y ? 1 : 2}</b>) : null}</g>);` | 6 | 5 | 5 |
| JS and TS `return x ? 1 : y ? { a: 1 } : z ? 2 : 3;` | 4 | 4 | 6 |
| C# `return x ? 1 : y ? new B { P = 1 } : z ? 2 : 3;` | 4 | 4 | 6 |

- **Existing tests do not depend on the old rule.** With both slices
  applied, `nix develop -c python -m pytest -q` gave 4,748 passes and 6
  skips, the same as before. No existing test observes the gap either, so
  the new cases are the only proof.
- **Other scores stay.** A comparison over 59,904 functions in about 7,000
  local source files (2,245 Java, 1,000 Go, 3,600 JS, TS, TSX and Vue, 124
  C++, and 51 in ten other languages) kept every name, range and CCN.
  16 cognitive scores changed: 5 Java lambda bodies, all lower, and 11 JS or TSX functions. Hand
  counts of three of those 11 match the new scores (`resolveDocgenOptions` 7,
  `Customer` 7, `MonitorTileCommit` 8). A fourth, `getUISelection`, moves
  from 6 to 7 where 8 is correct; the rest is the excluded comma case.
- **No added cost.** Both runs of that comparison took about 45 s of CPU
  time. The change removes checks and adds no per-token work.

Only three C# files were in the comparison, so C# rests on the cases above.

## Ordered slices

### 1. Finish braceless bodies at their own bracket depth

Type: Behavior

Status: done

Behavior: When a braceless `if` or loop inside a bracketed lambda body
finishes, at `;` or at the `}` of its inner block, the next statement scores
at the lambda's own level. A ternary in parenthesized JSX ends with its own
expression.

Proof: Add the first seven table rows as cases and require the slice 1
column. For the first two rows, put `next` on the line after the method and
check name, lines, CCN and cognitive complexity: `(f, 2–4, 3, 4)` in Java
for the two `if`s, then `(next, 5–5, 1, 0)`. Rows 1, 2, 3, 6 and 7 fail
before the change. Rows 4 and 5 are controls that pass before and after.
Add a `CHANGELOG.md` entry under Unreleased for the changed scores.

### 2. Keep a ternary open across the braces of an object in its arm

Type: Behavior

Status: done

Behavior: When a ternary arm is an object literal or initializer, its `}`
leaves the ternary open, so a conditional in the following arm scores at
its real depth.

Proof: Add the last two table rows for `.js`, `.ts` and `.cs`. They score 4
before this slice and 6 after it. The slice 1 cases stay green. Extend the
`CHANGELOG.md` entry.

## Verification

For each slice, run
`nix develop -c python -m pytest test/test_extensions/testCognitive*.py test/test_languages`.
[AGENTS.md](../../../AGENTS.md) requires the full suite before completion:
`nix develop -c python -m pytest`, then `nix develop -c make` for the format
checks.

## Plan review

Slice-plan refinement was not needed: each slice has one outcome, its own
failing cases and an observed edit in one file. This review identified no
remaining slice-specific concern.

## Execution

GitHub Actions `python-app.yml` (Python application) on `terryyin/lizard`,
`codex/finish-lambda-statements-at-their-bracket-depth`. The initial trunk claim
was unobserved. Codex observer `julia-a11bf87d` in `/Users/terryyin/git/lizard/.worktrees/finish-lambda-statements-at-their-bracket-depth`,
key `ci-watch-execution:terryyin/lizard:codex/finish-lambda-statements-at-their-bracket-depth:julia-a11bf87d`,
cell `g217:9`, session 95390, PID 87595, `/tmp/dough-ci-501/watch-oxKQOd`.

Slice 1 at `b0f1b74a` with the working changes in `testCognitiveStatementDepth.py`:
seven failures and two passing controls before the fix. Afterward all nine
passed through `summary` and `cogc` using `analyze`. The first seven rows
matched the slice 1 column, including names, line ranges and CCN for both
methods in each lambda case. The focused command above passed 3,898 tests
with 4 skipped. The archive move preserved the release text byte for byte
and `setup.py --version` returned 1.26.1 before and after.

Slice 2 on top of `56cd34a9` reproduced 4 instead of 6 in JavaScript,
TypeScript and C# while all nine earlier cases passed. After the fix,
`test_object_braces_keep_the_following_ternary_nested` observed 6 in all
three variants. The focused command passed 3,901 tests with 4 skipped.
Both independent reviews required no edits. Full pytest and `make` each
passed 4,760 tests with 6 skipped. Coverage reached 100% for
`cognitive_brace.py` and 96% overall. The style check passed.

## Execution complete

Product advice: no change. Both fixes match the maintenance goal. The
remaining 12 language-specific checks are already covered by the sibling
C-family story, which accounts for this change in its plan.
