# Give Go `for` headers, `case` clauses and index literals their own nesting depth

**Identity:** SEED-091#go-nesting-depth-remainders

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#go-nesting-depth-remainders).

## Goal and scope

With `-END`, a Go function's nesting depth follows its blocks in four more
places: the body of a `for` whatever its header holds, the clauses of a
`switch` or `select`, a header that holds a brace inside brackets, and
functions that use `def`, `try`, `catch`, `while` or `foreach` as a name. On
Go 1.23.4's standard library nothing but nesting depth changes, and Go
analysis with and without `nd` stays below a 3% slowdown.

Out, as the story lists: a level for `default`, a level for the block of a
plain `else`, and the same names in other languages.

## Current decisions

- Extend the design that #820 landed. Do not replace it. It has three
  parts:
  - `GoReader.handle_nesting_boundary`, the hook that
    `lizard_ext/lizardnd.py` calls for every token that can change the
    depth;
  - `function.go_header_braces` (`go_if_braces` before slice 2), which is a
    count while a header is open and `None` otherwise;
  - `mark_header_braces` (`_literal_tokens` before slice 3), which the
    tokenizer runs only inside an open header to mark the braces that belong
    to it.

  Slice 4 moved the three to `lizard_languages/go_nesting.py`.
- One rule for headers: an `if` or `for` header keeps its level until its
  body brace. A brace in the header belongs to the header when it follows
  an explicit type or sits inside parentheses or brackets. Slices 2 and 3
  extend this rule. They add no second recognizer.
- One rule for clauses: the level of a `case` belongs to the block of its
  `switch` or `select`, not to the next brace. The scratch change held it
  in that block's entry of `function.block_levels`, so the closing brace
  of the `switch` releases it through `close_block` as it does today.
- `GoReader.loops` names the words that open a level in Go. The extension
  already reads this attribute, and Groovy, Structured Text and Twig set it.
- Do not use `nesting_depth_tokens`. It cost 3.19% for Go with `nd`.
- `lizard_ext/nesting_depth_context.py` has 256 lines, over the 250-line
  check. The scratch change did not edit it or `lizardnd.py` (191 lines).
  If a slice finds it must edit `nesting_depth_context.py`, stop and refine
  this plan first.
- `lizard_languages/go.py` has 233 lines, and the scratch change took it to
  247 without comments. The slice that takes it past 250 moves the nesting
  depth part to a module of its own: `handle_nesting_boundary`'s logic,
  `_mark_header_braces`, `_OPERAND_STARTS` and `_LOOKAHEAD_TOKENS`. Only
  `lizard_languages/__init__.py` and `test/test_languages/testGo.py` import
  from `go.py`, and both import `GoReader` only.
- `test/test_languages/testGoNestingDepth.py` has 224 lines. Tests for
  `for` headers and for names go in new files beside it. Tests for clauses
  go in `testGoSwitchNestingDepth.py` (84 lines).
- Tests use `nesting_depths` from `test/test_languages/go_helpers.py`,
  which calls `FileAnalyzer.analyze_source_code` with `nd`.
- The baseline for slices 5 and 6 is a detached worktree of the master
  commit that the story branch starts from. Evidence goes to
  `.planning/evidence/go-nesting-depth/` in the execution checkout, which
  Git ignores.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  The project has no North Star.

## Decisive premises

Observed December 24, 2026 under Nix Python 3.9 at `dc76a016`, in the
preparation worktree. The scratch change was 20 added and 6 removed lines in
`lizard_languages/go.py` and was reverted afterwards. It did four things:

- set `loops` to `if`, `for`, `case` and `default`;
- opened a header at `for` as at `if`, in the hook and in the tokenizer, and
  added `for` and `range` to `_OPERAND_STARTS`;
- counted `[` and `]` in `_literal_tokens` and marked a `{` between them;
- handled `case` and `default` in the hook as decided above, and removed
  the rule that ends a clause at a closing brace.

| Consuming operation | Result |
| --- | --- |
| `nesting_depths` on every value under the story's Key examples, at `dc76a016` | Each gives the value the story states for master. |
| The same with the scratch change | Each gives the value the story promises. Also right: `fallthrough` between two clauses, a type switch, `case 1, 2:`, `for ; n > 0; {`, a header over several lines, and a `switch` inside a `for` with three parts. |
| `nix develop -c python -m pytest -q` with the scratch change | 2 failed, 5392 passed, 6 skipped. The two pin values this story corrects: `test_successive_case_clauses_still_stack` expects 3 and gets 2, and `test_literal_has_the_depth_it_has_outside_a_header` expects 1 for a literal with a three-part `for` around an `if` and gets 2, inside the header and outside it. |
| API results with `nd`, `ns` and `cognitive`, and without extensions, on 1,000 Go files (every eighth `.go` file under `~/go/pkg/mod`, sorted by path), `dc76a016` against the scratch change | 8,406 functions. Function lists, lines, NLOC, CCN, token counts, NS and CogC are equal. Nesting depth rises for 379 and falls for 331. None of these was read from the source. |
| `paired_benchmark.py --workload api --extension nd` on those 1,000 files, two launches | +3.07% with [-1.90%, 8.30%] at a load of 8.8 to 6.3, and +1.09% with [-1.12%, 3.36%] at 6.3 to 4.3. Screening only. |
| The same without `--extension`, one launch | +1.27% with [-0.05%, 2.61%] at a load of 4.3 to 4.0. Screening only. |
| `ls ~/.cache/lizard-pr-820` | Missing. The corpus of the #820 comparison was not kept. |
| `curl -sIL https://go.dev/dl/go1.23.4.src.tar.gz` | Answers with a length of 28,177,188 bytes. The download itself was not run. |

**Open: the cost.** The host was too busy to judge it, and one launch
cannot. The scratch change adds one comparison per Go token to the tokenizer
with and without `nd`, and one run of `_literal_tokens` per `for` header with
`nd`. Slice 6 measures it, and slice 7 runs only if it misses.

## Outside-in proof

| Promise | Slice | Proof |
| --- | --- | --- |
| `def`, `try`, `catch`, `while` and `foreach` open no level | 1 | New tests through `nesting_depths` |
| A `for` body is one level inside its `for` | 2 | New tests, and the corrected `test_literal_has_the_depth_it_has_outside_a_header` |
| A brace inside brackets stays in the header | 3 | New tests |
| A `case` runs to the next clause or the closing brace | 4 | New tests, and the test that pinned stacking now expects 2 |
| Only nesting depth changes on the standard library, and each change read is explained | 5 | Result comparison and a read sample |
| Below 3% for `api` and for `api` with `nd` | 6, 7 | 12 fresh launches each, combined |

Each new test fails on master, because master gives the other value the
story states.

## Ordered slices

### 1. Open a level only for Go's own keywords

Type: Behavior

Status: done

Behavior: Given a Go function that uses `def`, `try`, `catch`, `while` or
`foreach` as a variable or a label, when Lizard analyzes it with `nd`, the
name opens no level. `def := g()` followed by `return def + def` gives 0,
where master gives 3. A label `def:` on `for { if y { break def } }` gives 2,
where master gives 4.

Proof: new tests in `test/test_languages/testGoNestingDepthKeywords.py` fail
before and pass after.
`nix develop -c python -m pytest -q test/test_languages/testGo*.py` passes.

Result: each of the five names fails before as a variable (3) and as a label
(4), and gives 0 and 2 after. The Go test files pass (92).

### 2. Keep a `for` body one level inside its `for`

Type: Behavior

Status: done

Behavior: Given a `for` whose header holds two semicolons, a literal with an
explicit type, or braces inside parentheses, when Lizard analyzes the
function with `nd`, an `if` in the body is at depth 2. This covers the
story's `scan`, `for _, x := range []int{1, 2} {` and a function literal in
the header, which keeps its own depth of 1. A `for` with a body of one call,
followed by `if y { if y {…} }`, keeps 2. `for {`, `for cond {` and
`for _, x := range q {` keep their values.

`test_literal_has_the_depth_it_has_outside_a_header` then expects 2 for its
function literal, inside the header and outside it.

Proof: new tests in `test/test_languages/testGoForNestingDepth.py` fail
before and pass after. The Go test files pass with that one expected value
changed.

Result: the new tests fail before and pass after, and that one expected value
changed. The full suite passes (5,437). The state is now `go_header_braces`.

Learning: a literal after a compound assignment, as in
`for i := 0; i < n; i += []int{1}[0] {`, was not recognized, because
`_OPERAND_STARTS` lacked `+=`, `-=`, `&=`, `|=`, `^=`, `<<=` and `>>=`. They are
in it now, which also corrects an `if` header with such a literal.

### 3. Leave a brace inside brackets to its header

Type: Behavior

Status: done

Behavior: Given an `if` or `for` header with a brace inside brackets after a
name, when Lizard analyzes the function with `nd`, the body brace still takes
the level. `if m[key{1, 2}] {`, `if x := f[struct{}](); x {` and
`for i := m[key{1, 2}]; i < 3; i++ {` each give 2 for a nested `if`, where
master gives 1. `v := m[key{1, 2}]` before `if v { if y {…} }` keeps 2.

Proof: new tests, in `testGoNestingDepth.py` if it stays within 250 lines
and otherwise in a file of their own, fail before and pass after. The Go
test files pass.

Result: new tests in `testGoBracketNestingDepth.py` fail before and pass
after. The Go test files pass (111).

Learning: counting brackets is not enough. The body of a function literal
inside brackets holds blocks of its own, so `_mark_header_braces` marks a brace
only when the nearest open bracket or brace around it is a `[`.

### 4. Run a `case` clause to the next clause

Type: Behavior

Status: done

Behavior: Given a `switch` or `select`, when Lizard analyzes the function
with `nd`, each `case` is one level inside the statement and ends at the
next `case` or `default` or at the closing brace. The story's `choose` gives
2 and three clauses with one call each give 1, where master gives 3 for
both. A clause that holds `if y {…}` and then `if y { if y {…} }` gives 3,
and one that holds `v := T{1}` and then `if y {…}` gives 2. `default:` with
`if y {…}` keeps 1, and a `case` inside a `case` keeps 3.

`test_successive_case_clauses_still_stack` is renamed and expects 2. The
six other tests of `testGoSwitchNestingDepth.py` keep their values: they
hold the promise that a clause ends with its `switch`.

Proof: new tests in `testGoSwitchNestingDepth.py` fail before and pass
after. `nix develop -c python -m pytest -q test/test_languages/testGo*.py`
passes, and `go.py` and any module split from it are at most 250 lines.

Result: 16 of the 23 tests in the file fail before, and all pass after. The Go
test files pass (128). `go.py` passed 250 lines, so the nesting depth part is
now `lizard_languages/go_nesting.py`: the hook, `mark_header_braces` and their
tables. `go.py` has 150 lines.

Learning: the entry on top of `block_levels` at a clause is always the plain
number of its switch block. The features that push other objects there are
ones that the Go reader does not use.

### 5. Show that only nesting depth moves on the standard library

Type: Behavior

Status: done

Behavior: Given every `.go` file under `src/` of `go1.23.4.src.tar.gz`,
when the baseline and the story branch analyze it, function lists, lines,
NLOC, CCN, token counts, NS and CogC are identical, and every nesting depth
difference that is read is explained by slices 1 to 4.

1. Download the archive, record its SHA-256, and unpack it outside the
   checkout, under `~/.cache/lizard-go-nesting-depth/`.
2. Compare API results without extensions and with `nd`, `ns` and
   `cognitive`. Write the functions whose nesting depth differs to the
   evidence directory, with both values.
3. Read 36 of them from the source, as #820's review did: the 12 largest
   rises, the 12 largest falls and 12 spread evenly through the rest. Name
   for each the correction that explains it. Check that `RecordedSum` in
   `cmd/go/internal/modfetch/fetch.go` gives 4.

Proof: the comparison reports no difference outside nesting depth, and the
36 readings are recorded in this plan with no wrong turn. A difference that
no correction explains stops the slice: report it with its source lines.

Result, December 24, 2026, `d2350048` against `f5333304` under Nix Python 3.9
on the 6,784 files of the archive with SHA-256
`ad345ac421e90814293a9699cca19dd5238251c3f687980bbcae28495b263531`:

- 68,939 functions on each side. No difference without extensions, and none
  outside nesting depth with `nd`, `ns` and `cognitive`.
- Nesting depth rises for 3,083 functions and falls for 2,698. A run of each
  slice's commit shows which corrections moved each one: only `for` headers
  2,970, only clauses 2,605, only names 74, only brackets 2, several 130.
  `RecordedSum` goes from 3 to 4.
- An independent count over Go's own syntax tree (`go/ast`, Go 1.27.4) gives
  the same depth for all 68,213 functions that it matches by file and lines.
  On master 5,757 of them differ. The other 726 are in files that Go cannot
  parse, or start at a declaration without a body, where Lizard has the same
  boundaries on master.
- The 36 readings follow, by the deepest chain of blocks in the source. No
  wrong turn.

| Read functions | Master to branch | Explained by |
| --- | --- | --- |
| `testYCbCr`, `TestDrawOverlap`, `processSOS`, `TestReplaceOverlap`, `TestReader`, `TestNotEqual` | 1 to 7, 1 to 6, 3 to 8, 1 to 6, 1 to 5, 1 to 5 | nested `for` headers with semicolons |
| `TestMultiCont0` to `TestMultiCont3`, `TestMultiBreak0`, `TestMultiBreak1` | 1 to 5 | four nested `range` headers with `[]int{…}` |
| `StatusText`; `opirr` of arm64, ppc64 and mips; `oprrr` of loong64, mips, arm64 and ppc64; `vop` | 62 to 502, all to 1 | one switch, whose clauses stacked |
| `buildop` of s390x, arm64 and ppc64 | 69 to 3, 73 to 4, 119 to 3 | clauses, and a `for` with semicolons |
| `eql`, `GenerateMultiPrimeKey`, `checkTrace`, `dtoi`, `gostringw` | 1 to 3, 3 to 4, 2 to 3, 1 to 2, 1 to 2 | `for` headers with semicolons |
| `validType0` | 4 to 5 | a clause that continues after a block |
| `TestGo2C2Go`, `TestSimultaneousCancels`, `UserHomeDir`, `anonymous__2` in `loopclosure.go`, `testDisasm`, `fmtInteger` | 2 to 1, 3 to 2, 2 to 1, 4 to 2, 6 to 3, 8 to 2 | sibling clauses |

### 6. Measure the cost for Go with and without `nd`

Type: Behavior

Status: done

Behavior: Given the baseline and the story branch, the paired 95% upper
slowdown bound is known for Go `api` and for `api --extension nd`.

1. Build the timing corpus: every eighth `.go` file of slice 5's tree,
   sorted by path, copied flat into one directory. Record its file count
   and a hash list.
2. Run 12 fresh launches of each comparison in rotation with
   `.agents/skills/lizard-process-pr/scripts/paired_benchmark.py`, each with
   its own `--out`. Replace a launch only under the
   [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).
3. Combine each comparison with `combine_launches.py`.

Proof: two combined reports exist. If both say `passes`, skip slice 7. If
one says `confirmed-slowdown`, slice 7 runs. If one says `inconclusive`, its
gate stays pending: decide a quieter rerun of that whole comparison before
it starts.

Condition: a quiet host on AC power for 24 launches of about two minutes.
Check `uptime` and `pmset -g batt`, and that no other Lizard session is
timing. A launch starts only when the load is below 5. On December 24 the
load was 4 to 10 with other sessions running, which was too busy. On a busy
host, defer this slice and keep the results of slices 1 to 5.

Result, December 24, 2026, 19:10 to 19:52, `d2350048` against `f5333304`: 848
files, every eighth of 6,784, 10,585,284 bytes, 12 launches of each in
rotation. Each launch started at a load below 5.

| Workload | Combined change | 95% interval | Verdict |
| --- | --- | --- | --- |
| `api` | +0.56% | [-0.24%, 1.36%] | `passes` |
| `api --extension nd` | +2.60% | [1.68%, 3.52%] | `confirmed-slowdown` |

The load rose during two launches: to 6.9 in the first `api` launch and to 8.9
in the fourth `nd` launch (+4.65%). Both are kept. Slice 7 runs for `nd`.

### 7. Bring a slowed workload below 3%

Type: Behavior

Status: done

Applies only when slice 6 confirms a slowdown.

Behavior: Given the story branch, when the slowed comparison of slice 6 is
measured again with 12 fresh launches, its upper bound is below 3%, and the
tests of slices 1 to 4 and the comparison of slice 5 are unchanged.

Start with `cProfile` on the timing corpus for the baseline and the story
branch, sorted by own time. The first candidates are the two places that
run for every token or every loop:

- the tokenizer's test for a header keyword, which the scratch change
  wrote as two comparisons per token;
- `mark_header_braces` for a `for` header with no brace before its body, which
  is most of them.

If the profile names another owner, or the correction needs a different
design from the one decided above, stop and refine this slice first.

Proof: the Go test files pass, the comparison of slice 5 is repeated without
a new difference, and `combine_launches.py` reports `passes` for each
comparison that had missed. The host condition of slice 6 applies.

Progress: the profile named the two candidates above and the hook's work on
parentheses. Two of three `if` and `for` headers hold no brace to mark, and
one pattern match now tells, so they skip `mark_header_braces`. The tokenizer
tests each token once, and `(` and `)` leave the hook first. The results of
slice 5's comparison are byte-equal, and the full suite passes (5,469).

Learning: a conversion to a type with braces outside parentheses, as in
`for interface{}(n) == k {`, still lost a level of the header, which the goal
of this plan promises to keep. No function of the library has that form. The
type's braces now belong to the header too.

The tokenizer changed for every Go file, so 12 new launches of both
comparisons are declared here before the first one, not only of `nd`.

Result, December 24, 2026, 20:13 to 20:56, `d2350048` against `85172517` on the
corpus of slice 6, each launch started at a load below 5:

| Workload | Combined change | 95% interval | Verdict |
| --- | --- | --- | --- |
| `api` | -1.25% | [-1.82%, -0.67%] | `passes` |
| `api --extension nd` | +0.61% | [-0.08%, 1.30%] | `passes` |

## Verification

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After master has the change and its hosted checks pass, confirm the story's
`scan` and `choose` examples through the CLI with `-END` on updated master.
Delete `.planning/evidence/go-nesting-depth/` and
`~/.cache/lizard-go-nesting-depth/` at wrap-up.

## Plan review

Slice-plan refinement was not needed: the four corrections are independent
outcomes with their own examples, they extend two rules that the scratch
change exercised together, and the plan has seven slices.

No slice-specific concern remains for slices 1 to 5. The cost is not known
before slice 6. That is the outcome slices 6 and 7 own, not a premise of the
earlier slices, and slice 7 stops for refinement if the decided design
cannot meet the bound.

## Execution complete

Product advice: no change to the backlog or its order. The story delivers its
four corrections, and its review found nothing to correct. Two sibling pull
requests meet this change: #846 adds to `lizard_languages/go.py` and lands on
top of it, and #756 changes the default level words in `lizardnd.py`, which Go
no longer reads.
