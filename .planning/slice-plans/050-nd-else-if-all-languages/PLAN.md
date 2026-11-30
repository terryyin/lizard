# ND re-opens else-if bodies in every brace language

**Identity:** SEED-082#nd-else-if-all-languages

**Source:** [ND re-opens else-if bodies in every brace language (PR #754)](../../seeds/SEED-082-deferred-pr-corrections.md#nd-else-if-all-languages)

## Goal and scope

Users who read or gate on ND see an `else if` body counted at the same depth as
its `if` body in every language that writes `else if` with braces. PR #754
(head `6da684ca`, contributor branch `AbdelrahmanHafez/lizard:fix/nd-else-if-explicit-boundaries`,
maintainer edits allowed) merges with that complete fix and without its
`_EXPLICIT_BRANCH_ENDS` language list.

Excluded, per the seed: `elif`/`elsif`/`elseif` languages; Fortran, Lua and
Ruby `else if`, already ND 2 for the nested case; CCN, NS and cognitive
complexity; the braceless leak when several pending levels close together.

Key examples are the seed's table. All values are `max_nesting_depth` from
`FileAnalyzer(get_extensions([NestDepth()])).analyze_source_code`, the form the
ND tests use.

## Current decisions

- **Start condition.** Per the seed, execution starts only if PR #754 has no
  update after `6da684ca` by 2026-12-14. A newer head first goes through
  `lizard-process-pr` review; this plan applies only if that review still
  finds the list or the leak.
- **Where the work lands.** Build on the PR head and keep the contributor's
  commit. Push the slices to the contributor branch without force, then
  qualify and merge under `lizard-process-pr` sections 4 and 5, with the
  hosted merge guarded by the exact head SHA. Plan and backlog records go to
  trunk through the normal delivery path.
- **One ND rule, no language names.** `lizard_ext/lizardnd.py` keeps no
  language list. An `else` followed directly by `if` reuses the chain's level
  only while that level is still open (`levels_awaiting_body > 0`, braceless
  body). Once the previous body has closed it, the `if` opens the level again.
  "Directly" must ignore whitespace and newline tokens; the PR's
  `token_count` adjacency fails in R (premise 4).
- **Arrow-body ownership.** The leak is ND's block bookkeeping, not the else-if
  rule. The arrow's `{` is booked on the enclosing function, and its `}`
  closes on the arrow function, so the enclosing body's `}` pops the arrow's
  entry (premise 3). The fix books the brace on the function that closes it.
  It adds no JS-specific branch to the else-if rule.
- **Tests.** New else-if cases across languages go into a new
  `test/testNestingDepthElseIf.py`. The arrow cases go into
  `test/testJavaScriptNestingDepth.py` (135 lines). Both use the existing
  helpers in `test/testNestingDepth.py`. Every ND test file stays at most 250
  lines.
- **Local gate.** [AGENTS.md](../../../AGENTS.md) requires
  `nix develop -c python -m pytest` and `nix develop -c make` before
  completion; `lizard-process-pr` section 4 requires the same before accepting
  the corrected candidate. Focused runs use the ND test files named above.
- **Performance.** The changes touch only the `else`/`if` branch and brace
  bookkeeping in the optional ND extension. Qualification explains why the
  cost is unaffected, or runs the paired benchmark with the ND extension if the
  final diff adds per-token work.
- No Accepted ADR changes. ADR 0001 defines ND by control structures; this
  restores the `else if` body's structure level.

## Decisive premises

Observed on 2026-11-30 at `af840a11` (preparation workspace) and at PR head
`6da684ca` (scratch worktree, since removed), through `nix develop -c python`
with `FileAnalyzer(get_extensions(["nd"])).analyze_source_code`. Scratch edits
were reverted.

| # | Premise and operation | Observation and result |
| --- | --- | --- |
| 1 | The symptom reproduces on master and the PR. | Master: Kotlin, C++, Java, JS, TS, Scala and Groovy seed shape all 1. PR: C++ and Java 2; Kotlin, JS, TS, Scala and Groovy 1. |
| 2 | Removing the list fixes the brace languages and breaks no existing test. | PR head with the `_EXPLICIT_BRANCH_ENDS` clause deleted: Kotlin, C++, Java, JS, TS, TSX, JSX, Vue, Scala, Groovy, Swift, Go, Rust, C#, Dart, PHP, Solidity, Objective-C and Zig all 2. `#418` chain and `if(a)b;else if (c) d;` stay 1. Fortran, Lua, Ruby and Python nested cases stay 2. `python -m pytest -q`: 4128 passed, 7 skipped. |
| 3 | The JS leak is ND's arrow-brace bookkeeping, on master, without `else`. | Master: `function f(r){ if (r.p) { run(x => { return 1; }); } if (r.q) { if (c) { b(); } } }` gives 3 in JS, TS and TSX (expected 2); `(x) =>` and `const g = x => {…}` give 3 too; a `function(){…}` expression gives 1 in the else-if shape. A trace of `open_block`/`close_block` shows the arrow's `{` pushed on `f` (`[0, 1, 0]`), its `}` closing on `(anonymous)`, and `f` left at `[0, 1]` with the if level still on the stack. The seed's else-if shape gives 2 without the list. |
| 4 | The PR's adjacency check misses R's multi-line `} else if (b) {`. | PR head without the list: R single-line gives 2, multi-line gives 1. A trace at the `if` shows `prev_was_else` 21 and `token_count` 23: R counts the whitespace token between them. Master gives 1 for both. |

## Ordered slices

### 1. A block-bodied arrow function releases only its own brace

Type: Behavior

Status: planned

Proof: new tests in `test/testJavaScriptNestingDepth.py`, red on master:
the seed's arrow example `… if (r.q) { if (c) { b(); } } }` gives 2 in JS and
TS (today 3), and the same with `const g = x => {…}` gives 2. The arrow function
itself still reports ND 0, and existing ND, JS and TS tests stay green. Run the
ND test files, `test/test_languages/testJavaScript*.py` and
`test/test_languages/testTypeScript*.py`.

Behavior: an `if` body contains a block-bodied arrow function → a following
`if` with a nested `if` is analyzed → ND counts the nested `if` at 2, because
the first body's `}` released the first `if`'s level.

### 2. `else if` bodies nest like `if` bodies in every brace language

Type: Behavior

Status: planned

Proof: new `test/testNestingDepthElseIf.py`, red on the PR head for every
non-listed language: the seed's Kotlin example and the same shape in JS, TS,
Scala and Groovy give 2; the PR's C++ `allowed(...)` example gives 2; the R
multi-line example gives 2; the `#418` chain and `if(a)b;else if (c) d;` give
1; the seed's JS arrow else-if example gives 1. A scratch restore of
`_EXPLICIT_BRANCH_ENDS` makes the Kotlin/JS/TS/Scala/Groovy cases fail again;
a scratch `token_count` adjacency check makes the R case fail. Then the full
suite and `nix develop -c make` pass, and qualification records the
performance explanation or benchmark.

Behavior: an `if` whose braced body has closed, then `else if` with a nested
`if` in its body → the function is analyzed in any of these languages → ND is
2, and `lizard_ext/lizardnd.py` names no language.

## Concern evidence

Refinement was not needed: two Behavior slices, each one outcome with its own
red/green loop, and slice 1 is the evidenced prerequisite of slice 2's JS
example. This review found no remaining slice-specific concern.

## Dropped

Dropped on 2026-12-01 by the developer, with no slice executed. The start
condition failed: the contributor updated PR #754 to `70927cbe` on 2026-11-30.
A `lizard-process-pr` review of that head, merged onto master, found no
`_EXPLICIT_BRANCH_ENDS` list and no arrow-brace leak. Every seed key example
gave the expected ND, as did 30 further edge cases. Across 13,919 corpus
functions, boundaries and CCN were unchanged, and all 17 ND changes were
correct. The full suite and `make` passed. A paired API benchmark with ND
enabled was inconclusive on a loaded host (−1.3%, 95% CI −9.0% to +7.0%).
The review comment
(https://github.com/terryyin/lizard/pull/754#issuecomment-7293801021) asked
for a braceless-chain test (Kotlin, Scala and R) and for dropping the
unexercised `stacked_functions[-1] is function` guard. PR #754 continues as
an ordinary PR, and merging awaits that update and a quiet-host benchmark.
