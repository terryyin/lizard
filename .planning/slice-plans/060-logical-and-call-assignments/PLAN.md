# Preserve logical AND before assignments inside calls

**Identity:** SEED-094#and-before-assignment

**Source:** [Preserve logical AND before assignments inside calls](../../seeds/SEED-094-parser-review.md#and-before-assignment)

## Goal and scope

C and C++ users should see the decision to evaluate a call even when an
argument assigns a value. Keep the following function intact and distinguish
C++ reference declarations. Compare analysis time for both languages.
Other operand forms, changes to cognitive complexity and disposition of
[PR #721](https://github.com/terryyin/lizard/pull/721) are outside this change.

## Outside-in proof

Slice 1 owns every row. Pass filename and source strings to
`lizard.analyze_file.analyze_source_code` with the default processors and real
reader. For each row, use one named function followed by `void after(){}`
on the next line. Assert the complete ordered list of names and CCNs, including
`("after", 1)`. Run both suffixes except where marked.

| Input in the first function | Current CCN | Required CCN |
| --- | ---: | ---: |
| `return ok && test(y = 1);` | 1 | 2 |
| `bool x = a && f(y = 1);` | 1 | 2 |
| `if (ok && test(y = 1)) {}` | 2 | 3 |
| `for (; height > 0 && ranked(key, lower = node->lower); --height) { node = lower; }` | 2 | 3 |
| `return ok && test(y == 1);` | 2 | 2 |
| `return test(y = 1);` | 1 | 1 |
| C++ empty `void take(Value&& v = fallback()){}` | 1 | 1 |
| C++ local declaration `Value&& read(Value = fallback());` | 1 | 1 |
| C++ local binding `Value&& v = fallback();` | 1 | 1 |

## Current decisions

- `lizard_core/file_analyzer.py` counts a condition at `&&`. The C-like
  reader's `CppRValueRefStates` in `lizard_languages/clike_rvalue_ref.py`
  (207 lines) already decides when to undo that count. Keep the distinction
  there. Once context identifies a logical call, an argument's `=` cannot
  initialize a reference declared by the outer `&&`. A closing `);` alone
  cannot distinguish the return and initializer from the local declaration.
- Exercise this one rule across all four expressions. Preserve existing
  treatment of grouped assignments, operator names and reference defaults.
  Use a focused new test module for the paired expression and declaration
  cases. Keep the existing broader C/C++ suite as regression coverage.
  Follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  for CCN, function and language reader terminology.

## Decisive premises

Observed at `321408be` in this preparation worktree under Nix Python 3.9.

| Operation | Observation |
| --- | --- |
| `nix develop -c python -` calling the API above with `sample.c` and `sample.cpp` | The current column reproduces all eight undercounts and the controls. Every second function was `after` at 1. The existing grouped call test wraps the call in parentheses and misses the ungrouped failure. |
| Temporary trial in the reference scanner, same API matrix and `nix develop -c python -m pytest -q` | Using context before the left operand and a numeric operand to end a pending deduction at a call produced the required column and preserved every `after`. 4,817 passed, 6 skipped. Trial reverted. Its extra token tracking still needs timing if used. |
| Paired runner's `Worker` under `nix develop -c python -`, isolated `python -I` API workers, one measurement then stability request | Each of the four input sets below loaded one file, completed analysis and returned stable output. This checks the measurement route only. Slice 1 measures the actual change. |

## Ordered slices

### 1. Count the short-circuit call while preserving reference declarations

Type: Behavior
Status: planned

Behavior: When a function uses logical AND to guard a call with an assignment
in any of the example positions, analysis counts the operator once. Reference
declarations and the next function retain their own scores.

Proof: Add the matrix above in `test/test_languages/testLogicalAndCalls.py`.
Observe the failing rows first, then run
`nix develop -c python -m pytest test/test_languages/testLogicalAndCalls.py test/test_languages/testCAndCPP.py`.
After refactoring, run `nix develop -c python -m pytest` per
[AGENTS.md](../../../AGENTS.md). Review the final diff and measurements
before committing the tested change.

**Performance comparison.** Freeze the pre-change and candidate sources.
Prepare four fixed input directories, crossing `.c` and `.cpp` with ordinary
declarations and the matrix above. For ordinary code use
`int copy(int x){int y = x; return y;}`, adding the C++ parameter and
binding controls for C++. Keep each input set in a single source file.
On a quiet host check `uptime` and the busiest processes for competing
builds or benchmarks. Defer timing during contention. Run serially for each
directory with absolute paths and a fresh output outside the corpus.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$base" --candidate "$candidate" --corpus "$corpus" \
  --workload api --pairs 20 --seconds 2 --out "$report"
```

Retain revisions, host load, stable outputs, paired elapsed-time changes
and 95% intervals separately for all four runs. Repeat short batches
(under one second) with longer calibration. Investigate material slowdowns
in the scanner. The story specifies a comparison without a numeric cutoff.

## Plan review

Slice-plan refinement was unnecessary. One localized deduction rule and its
regression matrix fit one slice, with automated timing of the same change.
No remaining slice-specific concerns identified.

## Learnings

None beyond the observations above.

## Story obligations
