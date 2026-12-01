# A typeless abstract Scala def does not hide the next function

**Identity:** SEED-082#scala-typeless-abstract-def

**Source:** [A typeless abstract Scala def does not hide the next function](../../seeds/SEED-082-deferred-pr-corrections.md#scala-typeless-abstract-def),
a retrospective correction of SEED-082#forgive-remaining-bodyless-shapes
(plan 055 at
`ec686de95fc69c557e988fd6035f62e318f2b0ce:.planning/slice-plans/055-forgive-remaining-bodyless-shapes/PLAN.md`,
commits `14d58e02`, `8e1cebfc` and `82b33ecc` on `776b10a0`).
The defect is pre-existing, not a regression from plan 055.

## Goal and scope

A user who analyzes a Scala trait with `def size` (no parameters, no result
type, no body) sees the next function reported. A forgive directive before
`def size` is spent there, as plan 055 promised for parameterless `def`s.

Excluded: other Scala grammar gaps; any change to the directive rule in
`FileInfoBuilder.abandon_declaration()`.

Key examples are read as names in
`analyze_file.analyze_source_code("a.scala", code).function_list`, with
`G` = `{ if (a) 1 else 2 }`.

## Current findings

| Shape | Today (`82b33ecc`) |
| --- | --- |
| `trait A {\ndef size\ndef f(): Int = G\n}` | `[]` |
| `trait A { def size }\ndef f(): Int = G` | `[]` |
| directive before `def size`, then `def f(): Int = G` inside the trait | `[]` |
| `def size: Int`, `def size = 1`, `def run { … }` each then `def f()` | `f` |

## Cause

`ScalaStates._expect_function_dec`'s parameterless branch sets
`self._state = self._state_global` and drops the token that ended the name.
When that token is `def` or `}`, the next definition or the closing brace is
lost. `GoLikeStates._abandon_bodyless_declaration(token)` does the same fold,
directive spend and metric adjustment, and replays the token with
`self.next(self._state_global, token)`.

## Preserved promises

- Every `BODYLESS_DIRECTIVES` and `FUNCTION_DIRECTIVES` row in
  `test/testCommentOptions.py` stays green unchanged, including
  `Scala local parameterless def` (the enclosing function keeps its directive)
  and `Scala parameterless def with a nested function`.
- `test/test_languages/testScala*.py` stays green, including enclosing
  function NLOC and token counts for folded `def`s.
- No edit to `file_info_builder.py`, `code_reader.py` or
  `CodeStateMachine.fold_into_enclosing_function`.

## Current decisions

- **Reuse the shared helper.** Replace the parameterless branch body with
  `self._abandon_bodyless_declaration(token)`. One rule for a bodyless
  declaration in Go-like readers, Scala included. The helper spends the
  directive before the fold with the default `begun=True`; there the
  provisional `def` is still current and the enclosing function is stacked,
  so it is equivalent to plan 055's `begun=False` after the fold (premise 2).
  `scala.py` goes from 233 to 228 lines.
- **Tests.** Add rows to a Scala test file through `analyze_file`, or to
  `BODYLESS_DIRECTIVES` for the directive shape. Add no mock.
- **Local gate.** [AGENTS.md](../../../AGENTS.md) requires
  `nix develop -c python -m pytest` and `nix develop -c make` before
  completion. Focused: `test/testCommentOptions.py` and
  `test/test_languages/testScala*.py`.
- No Accepted ADR changes.

## Decisive premises

Observed on 2026-12-01 at `82b33ecc` and in a temporary detached worktree at
`82b33ecc` with the scratch edit (since removed), through
`analyze_file.analyze_source_code`.

| # | Premise and operation | Observation and result |
| --- | --- | --- |
| 1 | The typeless shapes hide `f`, before and after plan 055. | `[]` for all three rows above at `82b33ecc` and at `e78b73f9`. |
| 2 | The shared helper fixes them and changes nothing else. | Scratch: the three rows report `f`; `def size: Int`, `def size = 1`, `def run {…}`, the local guard (`["g"]`) and the nested boundary (`["inner"]`) are unchanged. `nix develop -c python -m pytest -q`: 4297 passed, 6 skipped. `scala.py` 228 lines. |

## Ordered slices

### 1. A typeless abstract Scala def reads its next token in the enclosing scope

Type: Behavior

Status: done

Proof: new rows, red at `82b33ecc`: `trait A {\ndef size\ndef f(): Int = G\n}`
→ `["f"]`; `trait A { def size }\ndef f(): Int = G` → `["f"]`; and a
`BODYLESS_DIRECTIVES` row with the directive before `def size` → `["f"]`.
Run `test/testCommentOptions.py` and `test/test_languages/testScala*.py`,
then the full suite.

Behavior: a Scala trait declares `def size` with no type or body, followed by
another `def` or the closing brace → the file is analyzed → the next function
is reported, and a directive before `def size` is spent there.

## Accepted proof

- The two cases in `testScalaDeclarations.py` and the typeless abstract
  case in `testCommentOptions.py` reported `[]` on `527587cc` before the
  parser edit and `['f']` after it.
- The focused Scala and comment directive suites passed (89 tests),
  including the enclosing-function metric and directive cases and the
  nested-function directive case.
- `nix develop -c python -m pytest` passed (4,329 passed, 6 skipped).
  `nix develop -c make` passed its coverage and style checks.
- The independent refactor review found no changes needed.

## Execution context

Story Branch Mode uses `origin/master` for source freshness and
`origin/codex/a-typeless-abstract-scala-def-does-not-hide-the` for slice
publication. The published Take is `527587ccc2ac992e5413c0983b1edbb0ac807a8d`.
The Codex coordinator `koharu-59d8570c` observes the `python-app.yml`
push workflow on the execution branch through `/tmp/dough-ci-501/watch-Lsuu7v`.

## Concern evidence

Refinement was not needed: one slice, one reader, a five-line product change
settled by premise 2. This review found no remaining slice-specific concern.

## Execution complete

Product advice: No backlog changes. The analyzer reports the next function
in all three regression cases. The shared declaration helper preserves the
existing directive and metric behavior covered by the Scala suites.
