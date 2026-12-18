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
Status: done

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

## Execution

- Aino-chan, Story Branch Mode, `SEED-094#and-before-assignment`, publisher
  `dashboard-territory.local-lizard`. Started from `590193f9a2da7667fc68589dd7dff5d689d253f1`.
  Take `1f0dd451d5606b0594c142216a4fa091b8792ae5` accepted on `origin/master`
  (claim CI unobserved) and published to the execution branch.
- Execution checkout `/Users/terryyin/git/lizard/.worktrees/preserve-logical-and-before-assignments-inside-c`,
  branch `codex/preserve-logical-and-before-assignments-inside-c`.
  Integration checkout `/Users/terryyin/git/lizard`, target `origin/master`.
- GitHub Actions `python-app.yml` (Python application), observer key
  `ci-watch-execution:terryyin/lizard:codex/preserve-logical-and-before-assignments-inside-c:aino-94fd8ed5`,
  coordinator `aino-94fd8ed5`, directory `/tmp/dough-ci-501/watch-hqLYEN`,
  PID 30814, session 83998, cell `g34:7`. Stopped with exit confirmed,
  zero unread events and pending CI unobserved. Resumed with the same checkout,
  repository, branch and workflow, coordinator `aino-94fd8ed5-resume`,
  directory `/tmp/dough-ci-501/watch-uOaf1P`, PID 89936, session 10348,
  cell `g85:6`.

## Learnings

The reader tracks the token before the left operand. For the planned
expression contexts and a decimal operand, a call opener after an identifier
ends the pending reference deduction. An initializer before the call opener
can still initialize a reference.

### Slice 1 verification and resume

- Before editing the reader, the new API matrix reproduced all eight
  undercounts and seven passing controls. After editing, all 176 focused
  cases passed, including the ordered function names and CCNs. Independent
  refactor review found no changes needed. The full pytest run and `make`
  passed with 4,832 passed and 6 skipped each.

### Timing results

The developer requested starting immediately after the host load review.
The runs used Territory.local with 16 logical CPUs, an active voice worker
and intermittent browser tests. Interpret the following as measurements
under load. All four inputs ran serially with 20 alternating pairs and
two-second calibration against the Take plus reader blob
`444345fdc5ec4080af8f1951fd7b9989e7784b84` versus the unchanged Take.
The shortest measured batch was 1.99 seconds. All workers returned stable
outputs. Ordinary outputs matched across versions.

| Input | One-minute load before → after | Paired elapsed change | 95% interval |
| --- | --- | ---: | ---: |
| Ordinary C | 9.19 → 7.56 | +1.29% | −4.56% to +7.50% |
| Ordinary C++ | 7.89 → 12.99 | +1.55% | −4.56% to +8.06% |
| Examples C | 12.27 → 11.17 | +8.45% | +1.45% to +15.92% |
| Examples C++ | 10.77 → 20.12 | +4.22% | −3.64% to +12.74% |

All four reports returned `bound-not-met` (exit 1) for the tool's default
3% upper bound. The story sets no cutoff. The scanner saves the preceding
token on every token and checks expression context at a pending `&&`.
To investigate the C result, a diagnostic alternated the two real scanners
in one process through the same API, 300 pairs of ten calls per example file.
Only the four intended CCNs per language changed. Median paired CPU time rose
2.55% in C and 2.89% in C++. Geometric mean changes were +3.96% and +6.18%.
A scanner cost is plausible. Host variability prevents isolating its size
from these elapsed timings. Logs, run records, inputs and reports are in
`~/.cache/lizard-SEED-094-94fd8ed5/evidence` on the execution host.

## Story obligations

### G1. Timing after a deferral for host activity
Reported: slice 1 — "The coordinator observed competing builds and tests during verification."
Story clause: "Compare C and C++ analysis time on ordinary declarations and on these examples on a quiet host."
Disposition: proved by slice 1: Timing results above, under the developer's instruction to start now after disclosure of host activity.

## Execution complete

Product advice: No change to priorities. The correction fits parser maintenance.
Keep PR #721 separate. The shared-host timings cannot establish a 3% bound.

The only implementation commit is `12626996e430cbc0cf69612600742f95cd659c6f`
on the execution branch. Public API unit tests drove the change. No existing
test was removed or weakened. The reader owns the distinction under ADR 0001.
No correction plan is needed. Process evidence is recorded at ODF-557.
