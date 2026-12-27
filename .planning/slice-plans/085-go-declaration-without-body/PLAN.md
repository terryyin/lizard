# Report the Go function that follows a declaration without a body

**Identity:** SEED-102#go-declaration-without-body

**Source:** [Story and examples](../../seeds/SEED-102-go-declaration-without-body.md#go-declaration-without-body).

## Goal and scope

A Go function or method declared without a body ends where its declaration
ends. It is not reported, and the function, `type` or `var` after it keeps its
own result.

Out, as the story lists: the array-result shape from #846 stays reported as one
line, `#lizard forgives` around the declaration is not promised, and the other
languages built on `GoLikeStates` are not promised.

## Current decisions

- One rule, in `GoStates._expect_function_impl` of `lizard_languages/go.py`:
  while a signature waits for its body, a token that can only start the next
  top-level item ends the declaration without a body. Those tokens are `;`,
  `type`, `var`, `const`, `import`, and a `func` that starts a declaration.
  The token is then read in the enclosing scope. The end of the file ends the
  declaration the same way.
- A `func` starts a declaration when it is a plain token or its
  `signature` kind is `declaration`. `go_function.signature_token` already
  decides this, so a function type in a result (`func f() func() int {`) and a
  method after the declaration (`func (t T) m() {`) need no second recognizer.
- Do not decide by the line break in `GoReader.preprocess`. That hook runs
  ahead of the state machine when another token processor reads ahead, and
  the scratch attempt broke
  `testGoNestingDepthTokenLookahead.py::test_literal_when_an_extension_reads_ahead`.
- The declaration is dropped as the other readers drop theirs:
  `context.abandon_declaration()` then `fold_into_enclosing_function()`.
- The array-result path (`array_literal`, `_finish_result`,
  `statemachine_before_return`) keeps reporting its declaration. The new rule
  applies only when `array_literal` is false.
- `lizard_languages/go.py` has 206 lines; the scratch change took it to about
  220. `test/test_languages/testGoDeclarations.py` has 169 lines, so the new
  tests go in a new file beside it,
  `test/test_languages/testGoBodylessDeclarations.py`, using
  `get_go_function_list` as that file does.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  The project has no North Star.
- Local gate before completion, from `AGENTS.md`: `nix develop -c make`.

## Decisive premises

Observed December 27, 2026 under Nix Python 3.9 at `985e59e7`, in the
preparation worktree. The scratch change was 17 added and 5 removed lines in
`lizard_languages/go.py`, implementing the rule above, and was reverted
afterwards.

| Consuming operation | Result |
| --- | --- |
| `analyze_file.analyze_source_code('a.go', ...)` on every Key example of the story, at `985e59e7` | Each gives the `Actual` or "today" result the story states. The new tests fail without the change. |
| The same with the scratch change | Each gives the expected result: `d` and `e` only, with their own lines and CCN. Also right: `func f() func() int {`, `func g() func(t T) m {`, a method after the declaration, a `const` after it, and a `//go:linkname` comment before it. |
| `nix develop -c python -m pytest -q` with the scratch change | 5688 passed, 6 skipped. No existing test reads the old result. |
| The same with the line-break variant in `preprocess` | 1 failed, as named under Current decisions. |

Not measured: speed. The change adds comparisons only while a signature waits
for its body, not per token.

## Outside-in proof

| Promise | Slice | Proof |
| --- | --- | --- |
| The function after a declaration without a body is reported under its own name, lines and CCN; the declaration is not reported | 1 | New tests through `get_go_function_list` for the story's table and each listed variation |
| Declarations with a body, a braced result type, a result list over lines and a declaration at the end of a file keep today's result | 1 | Tests for those three examples, and the existing Go suites |
| The #846 array-result shape stays reported | 1 | Existing `testGoDeclarations.py` tests stay green unchanged |

## Slices

### 1. A Go declaration without a body ends at the next top-level item

Type: Behavior
Status: done
Proof: `nix develop -c python -m pytest test/test_languages/testGo*.py`, then
`nix develop -c make`.

Behavior: a Go source holds `func asm2()` followed by `func d(x int) int { ... }`
→ analyze the file → `d` is reported with its own lines and CCN, `asm2` is not
reported, and every variation under the story's Key examples gives `d` and `e`
only. The three "keep today's result" examples and the #846 tests are unchanged.

## Concern evidence

Refinement was not needed: one rule, one proof loop, and the scratch change
showed its size. This review found no remaining concern for slice 1.

## Learnings

- `GoLikeStates._abandon_bodyless_declaration` already drops a declaration for
  Kotlin and Scala. The rule calls it, so `go.py` adds no second way to drop one.
- `python -m pytest` under `make` at the finished change: 5967 passed, 6 skipped.
  Before the change, 26 of the 35 new tests failed; the other 9 pin results that
  stay as they were.

## Execution complete

Product advice: no change. The story is delivered as refined, no defect was
found in review, and the backlog order stands.
