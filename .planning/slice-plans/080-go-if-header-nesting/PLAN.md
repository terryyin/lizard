# Keep a Go `if` header inside the level the `if` opened

**Identity:** SEED-091#pr-820-go-if-initializers

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-820-go-if-initializers)
and [PR #820](https://github.com/terryyin/lizard/pull/820) at
`dc7e654226716bc677e36ecb2b5597514150fda6`.

## Goal and scope

With `-END`, the body of a Go `if` is one level inside its `if`, whatever
the header holds: an initializer semicolon, a literal with an explicit type,
or braces inside parentheses or brackets. A `case` or `default` clause ends
at the closing brace of its `switch` or `select`. Go analysis without
nesting depth pays nothing, and with it stays within the 3% bound. Then
PR #820 is resolved. `for` headers, successive `case` clauses, `else if`
bodies and a `map` result type split across lines are out, as the story
lists.

## Current decisions

- **Changed December 23 by the developer: land the PR's own design.** The
  replacement from master was chosen first, for its size and because it
  left the tokenizer alone. Slices 1 to 4 delivered it on the story branch.
  It then missed the speed bound with `nd` twice, at 4.46% and, after the
  one set lookup, at 3.19% with [2.44%, 3.95%]. The PR's design screened
  faster than master. The decisions below about the hook, the tokenizer and
  `go_function.py` describe that replacement and no longer bind slices 5 to
  8.
- Take the PR's commits onto the story branch by a merge, so the
  contributor's history lands with the story and GitHub marks #820 merged
  when the branch reaches master. In `lizard_languages/go.py` the merge
  keeps the PR's side: the replacement hook goes. The story branch's tests
  stay, because they state the story's examples and pass on the PR's
  design.
- The existing owner is `nesting_depth_tokens`, which `lizard_ext/lizardnd.py`
  calls when a reader defines it. Kotlin uses it to track its own groups and
  statement boundaries. Give `GoReader` this hook. Add no second hook, and
  do not edit `lizardnd.py`, which has 375 lines.
- With the hook, the extension stops counting `(` and `)` itself. The Go
  hook calls `context.open_condition()` and `context.close_condition()` for
  them, as the extension does today.
- One rule serves the header. From `if` to the body brace the condition
  stays open, so a semicolon ends nothing. A brace there is held with
  `context.open_expression` and released with `context.close_expression`,
  so it does not take the level. The body brace is the first `{` outside
  every group that does not follow an explicit literal type.
- An explicit literal type starts at `map`, `struct`, `func`, or a `[` that
  cannot index: after an operator, a separator or `if`, or first on its
  line. It ends at the first token that cannot continue a type. A `(` ends
  it too, unless the type has `func`, because `[]byte(s)` is a conversion.
- A function literal's body inside a header holds ordinary statements. Its
  own `if`, `for` and braces behave as they do outside a header.
- The PR's lookahead in the tokenizer, its `handle_nesting_boundary` hook,
  its token pattern and its `go_function.py` changes are not ported. Its
  handling of custom tokenizers and of processors that read ahead is not
  needed, because the hook reads the tokens the extension receives.
- `go.py` has 130 lines and stays under the 250-line check. `testGo.py` has
  200 lines. Put the tests in `test/test_languages/testGoNestingDepth.py`
  and port the PR's `TestGoNestingDepth` cases that fit the scope.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge, close or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  No North Star topic exists for this work.

## Decisive premises

Observed December 22 under Nix Python 3.9.11 in this checkout at master
`3098af7b`, in an export of the PR head merged into that master, and with a
scratch change to `lizard_languages/go.py` in this checkout that was
reverted. The scratch change is the hook described above, without the
function literal rule. It is kept as local evidence in the integration
checkout at `.planning/evidence/pr-820/scratch-go-reader-hook.patch`, with
the comparison script `compare-corpus.py`.

| Consuming operation | Result |
| --- | --- |
| `FileAnalyzer(get_extensions(['nd']))` on the seed's key examples, master | `send` and the four other headers give 1, and `switch` followed by `if` gives 2, as the seed states. |
| The same call with the scratch change | Every value under Key examples. `for i := 0; i < n; i++` keeps 1, and two `case` clauses with a nested `if` keep 3, as the story allows. |
| The same call on the merged PR head | Equal to the scratch change on every key example. |
| The PR's `testGo.py` (29 tests) against master | 8 fail and 21 pass. The 8 are the nesting depth tests that master gets wrong, so they discriminate. |
| The same file against the scratch change | 28 pass. The one failure is the `map` result type split across lines, which the story leaves out. |
| `python -m pytest` with the scratch change | 5,017 passed, 6 skipped. No existing test reads the changed values. |
| `analyze_source_code` with and without `nd` on 2,753 Go files, every third file of this host's Go module cache, 22,837 functions | Names, lines, NLOC, CCN and token counts are equal for master, the scratch change and the PR. Nesting depth differs from master for 787 functions with the scratch change and 783 with the PR. |
| The same run, scratch change against the PR | 4 functions differ, all of one kind: a function literal in a header's call argument with two sibling `if`s. The PR gives 1, which is right. The scratch change gives 2. Slice 2 owns this. |
| `git merge-tree` of the PR head into master | Clean. |
| `paired_benchmark.py --help` | Offers the `api` workload with `--extension`. |
| `gh pr view 820` | Open, maintainer edits allowed, checks pass with web skipped. |

**Open: the standard library comparison.** The corpus above is a module
cache, not the Go standard library the story names, and NS and CogC were
not compared. No Go toolchain is installed on this host. Slice 4 freezes
the corpus and settles it.

**Open: the cost.** Timing during preparation was useless: the host load was
7.75, and the same master run took 19.9 and 34.6 seconds. Without `-END`
the hook is never called. With `-END` it adds a generator and a few
comparisons to every Go token. Slice 5 settles it.

## Ordered slices

### 1. Keep an `if` header inside its level

Type: Behavior

Status: done

Behavior: Given a Go `if` whose header has an initializer semicolon, a
literal with an explicit type, or braces inside parentheses or brackets,
when Lizard analyzes it with `nd`, a nested `if` in its body is one level
deeper than the outer `if`, and a following `if` is a sibling.

Start from the scratch patch. Check it against the decisions above rather
than applying it unread.

Proof: `testGoNestingDepth.py` through `FileAnalyzer` with the `nd`
extension. It holds the seed's first three key examples and the PR's cases
for initializers, literals in the condition, logical operators and a line
break after the initializer. Include the cases that keep their value:
a plain nested `if` 2, `a := 1; b := 2` before nested `if`s 2, and
`if []byte(s)[0] == 1 {` with a nested `if` 2. Then
`test/test_languages/testGo.py` and the full suite.

Observed December 22: `TestGoIfHeaderNestingDepth` has 16 tests, of which
11 failed before the `go.py` change. With it, the two Go test files give
35 passed, the full suite 5,102 passed and 6 skipped, and `make` exits 0.
The scratch patch's `}` rule for `case` clauses was left to slice 3, so
`switch` followed by `if` still gives 2 here.

### 2. Read a function literal in a header as ordinary statements

Type: Behavior

Status: done

Behavior: Given a function literal inside an `if` header, when Lizard
analyzes it with `nd`, the literal's own nesting depth is what the same
body gives outside a header, and the enclosing function's nested `if` is
still at 2.

Proof: tests in the same file. A literal in a call argument with two
sibling `if`s gives 1, where the slice 1 candidate gives 2. A literal with
a `for` clause and a nested `if` gives the same depth as outside a header.
`if g := func() bool { return y }; g() {` gives the enclosing function 2.

Observed December 22: `TestGoFunctionLiteralInIfHeader` has 3 tests. The
sibling `if` test failed before the change with the literal at 2. The two
Go test files give 38 passed, the full suite 5,105 passed and 6 skipped,
and `make` exits 0. Literals with `struct`, `interface` or `[]func()`
result types, nested literals and two literals in one call were probed
once by hand and have no committed test; slice 4's corpus covers them.

### 3. End a `case` clause at the closing brace of its `switch`

Type: Behavior

Status: done

Behavior: Given a `switch` or `select` followed by another statement, when
Lizard analyzes it with `nd`, the statement after the closing brace is at
the depth of the `switch`, not of its last clause.

Proof: `switch x { case 1: println(x) }` followed by `if y { println(x) }`
gives 1, where master gives 2. The PR's `select` case with a following `if`
with an initializer gives 2. Two `case` clauses with a nested `if` keep 3,
so the stacking the story leaves out is not changed by accident.

Observed December 22: `TestGoCaseClauseNestingDepth` has 6 tests in
`testGoSwitchNestingDepth.py`, a second file because the first would have
passed 250 lines. Both share `go_helpers.py`. Four tests failed before the
change. The three Go test files give 44 passed, the full suite 5,111 passed
and 6 skipped, and `make` exits 0. `default` opens no level; only `case`
does. Type switches and a `switch` with an initializer have no committed
test; slice 4's corpus covers them.

### 4. Explain every difference from the PR on the Go standard library

Type: Behavior

Status: done

Behavior: Given the slice 3 candidate, master and the merged PR head, when
all three analyze the Go standard library, function lists, NLOC, CCN, token
counts, NS and CogC are equal between the candidate and master. Every
nesting depth difference between the candidate and the PR is one of the
kinds the story lists.

1. Freeze the `src` directory of one Go release outside the checkout and
   record its version. Fetch the source archive; no toolchain is needed.
2. Analyze it with master, the candidate and the merged PR head: once
   plain, once with `nd`, `ns` and `cognitive`. Adapt `compare-corpus.py`.
3. List the functions that differ between the candidate and the PR, with
   the kind of each. Read a sample of 30 candidate changes from master and
   confirm each is a correction.

This is the probe for the open corpus premise. A difference outside the
story's list, or any difference outside nesting depth, stops slice 6 and
changes slices 1 to 3.

Proof: the list of differing functions with the kind of each, kept as
[local evidence](../../../.agents/skills/lizard-process-pr/SKILL.md#keep-evidence-local).

Observed December 22 on the `src` directory of Go 1.23.4 (source archive
sha256 `ad345ac4…b263531`), 6,784 files and 85,833 functions, with the
candidate at `d8671160`, master at `f740f34d` and the PR head merged into
that master:

- Candidate against master: the plain run is equal. With `nd`, `ns` and
  `cognitive`, function lists, NLOC, CCN, token counts, NS and CogC are
  equal. Nesting depth differs for 1,835 functions: 862 rise and 973 fall.
- Candidate against the PR: one function differs,
  `cmd/go/internal/modfetch/fetch.go` `RecordedSum`. Its line 591 is
  `if !goSum.status[modSum{mod, h}].dirty {`, the named literal inside an
  index that the story lists. The candidate gives 4, which is the value
  read by hand. Master and the PR give 3. Nothing else differs.
- Of 36 changes read from the source, none is a wrong turn. 19 equal the
  depth read by hand, and 16 keep a remainder from `case` stacking or a
  `for` header, which the story leaves out. One, a function of 492 lines,
  was confirmed in direction only.
- The `map` result type split across lines does not occur in this corpus.

Found beside the story, equal in all three: a Go identifier named `def` or
`try` opens a level, because the extension's loop words include them.
`def := g()` with two later uses gives 3. 19 of the changed functions hold
such a name. No story holds this yet.

The corpus and the three source trees are in `~/.cache/lizard-pr-820/`, and
the lists in the execution checkout's `.planning/evidence/pr-820/`.

### 5. Put the PR's design on the story branch

Type: Behavior

Status: done

Behavior: Given the story branch with the PR head merged in, when Lizard
analyzes Go with `nd`, every Go nesting depth test of the PR and of slices
1 to 3 passes on the PR's implementation, and the replacement hook is gone.

1. Refresh the PR head. Merge it into the story branch. The only conflict
   is `lizard_languages/go.py`; keep the PR's side there, and take the PR's
   `go_function.py` and `lizardnd.py` as they merge.
2. `test/test_languages/testGo.py` would have 445 lines after the merge and
   has 200 on master. Keep it as on master. Move the PR's
   `TestGoNestingDepth` cases that slices 1 to 3 did not already port into
   the Go nesting depth test files, each under 250 lines, without changing
   an expected value. A case that only repeats a ported one is dropped.
3. Read the PR's production change, 131 lines in `go.py`, `go_function.py`
   and `lizardnd.py`, against the story's scope and its list of what is not
   promised. Return a defect as a finding; do not redesign.

Proof: the Go test files, then the full suite and `make`, on the merged
tree. The merge commit keeps the PR head as its second parent.

Observed December 23: merge `a7313b21` has parents `2549df13` and the PR
head `c0dfe77f`, and its three production files equal the PR head.
`testGo.py` is back to 213 lines, master's plus the PR's tokenizer test.
Seven PR cases repeated ported ones and were dropped. The other two are in
`testGoNestingDepthTokenLookahead.py`. 27 Go nesting depth tests remain,
the full suite gives 5,358 passed and 6 skipped, and `make` exits 0. The
refactor pass changed comments only.

Read against the story, the PR's change gave the same results as master
without `nd` on 66 probe snippets. Only `GoReader` defines
`handle_nesting_boundary`. Left as they are, for the developer:

- G1 under Story obligations. The PR's design counts parentheses and marks literals with an explicit type but does not follow brackets after a name. The story takes #820's results as its reference and leaves the index case out. A type argument in an initializer is the same mechanism in another place, and no function of the slice 4 corpus has one. Reported to the developer at completion.
- A custom `token_class` whose tokens are not strings now raises in
  `GoReader.generate_tokens`. Nothing in the repository passes one.
- The open `if` header is held in four places: the tokenizer, the hook,
  `function.go_if_braces` and `GoStates.reading_tokens`.

### 6. Show what the PR's design changes on the Go standard library

Type: Behavior

Status: done

Behavior: Given the slice 5 candidate and current master, when both analyze
the slice 4 corpus, function lists, NLOC, CCN, token counts, NS and CogC
are equal, or each difference is the split `map` result type the story
names and is shown apart. Every nesting depth difference from the slice 4
replacement candidate is a kind the story lists.

Reuse the slice 4 scripts and its frozen corpus. Export current master and
the candidate as source trees first.

This repeats slice 4 for the design that lands. A difference outside the
story's list stops slice 8.

Proof: the comparison summary and the list of differing functions, kept as
local evidence.

Observed December 23 on the slice 4 corpus, 6,784 files, with master at
`ab65043f`, the candidate tree `16542abd` and the slice 4 replacement
merged with the same master, tree `47570265`:

- Each tree lists 68,939 functions. Slice 4 had 85,833: master moved in
  between and no longer lists 16,894 of them, such as `String` in
  `*_string.go`. All three trees share that master.
- Candidate against master: the plain run is equal. With `nd`, `ns` and
  `cognitive`, function lists, NLOC, CCN, token counts, NS and CogC are
  equal. Nesting depth differs for 1,774 functions: 835 rise and 939 fall.
- Candidate against the replacement: one function differs, `RecordedSum`
  again, the named literal inside an index. The candidate gives 3, as
  master does. The other 1,774 changes have the same value in both designs.
- Of 15 more changes read from the source, 11 equal the depth read by hand
  and 4 keep a remainder from `case` stacking or a `for` header.
- Neither the split `map` result type nor G1's type argument occurs in the
  corpus, so it shows nothing about them.

### 7. Show that Go analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the slice 5 candidate and current master, when Lizard
analyzes Go through the API, with and without `nd`, the paired 95% upper
slowdown bound is strictly below 3%.

Run 12 fresh launches each of `api` and `api --extension nd` on
`~/.cache/lizard-pr-820/corpus-go-every40`, in rotation. Write the
comparisons, the trees and the replacement rule down before the first
launch. Each launch waits until no other benchmark runs and the one-minute
load is below 5, and is replaced once when its own report records a load of
5 or more or is invalid.

If a bound is not met, slice 8 does not start: stop and report.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Written down December 23 before the first launch: two comparisons, `api`
and `api --extension nd`, 12 launches each, 24 in rotation, none added
afterwards. Baseline is master `ab65043f`. Candidate is the story branch
at `8cc5458c` merged with that master, tree `16542abd`, which differs from
it in the PR's three files only. Both are exported under
`~/.cache/lizard-pr-820/` as `master2` and `candidate-pr`. The corpus is
`corpus-go-every40`, as before. A launch waits until no other benchmark
runs and the one-minute load is below 5. It is replaced once, by a fresh
launch under the same wait, when its own report records a load of 5 or
more before or after it, or is invalid, and never for its result.

Result, December 23, 07:21 to 07:49, loads of 1.4 to 3.6, no launch
replaced: both comparisons pass. `api` gives -6.52% with [-6.97%, -6.07%],
and `api --extension nd` gives -2.59% with [-2.99%, -2.17%]. The PR's
design is faster than master on both.

History of this slice on the replacement, which it measured as slice 5
before the route changed:

Written down December 22 before the first launch: two comparisons, `api`
and `api --extension nd`, 12 launches each, 24 in rotation, none added
afterwards. Baseline is master's production files at `f740f34d`, which
`ee3f835a` leaves unchanged. Candidate is `d8671160`. The corpus is every
40th file of the slice 4 corpus in sorted order: 170 files, 2.5 MB, in
`~/.cache/lizard-pr-820/corpus-go-every40`. The whole corpus cannot serve:
a batch is at least one pass over it, which takes a minute or more with
`nd`, so one launch of 20 pairs would take most of an hour. Launches start
only when no other Lizard benchmark runs and the one-minute load is below
5.

First result, December 22, candidate `d8671160`, load 1.4 to 4.1: `api`
passes with [-0.35%, 0.51%]. `api --extension nd` is a confirmed slowdown,
4.46% with [3.92%, 4.99%].

The hook then got the one set lookup: a token that bounds nothing is
passed on after one lookup, and so is a header token outside a literal
type. Written down before the second set of launches: the same two
comparisons, corpus and baseline, 12 launches each in rotation, none added
afterwards, on the working tree copied to
`~/.cache/lizard-pr-820/candidate3`.

The second set ran from 17:41 to 18:22 on December 22. From 17:49 another
session's test and corpus runs loaded the host, up to a load of 21.8, and
six launches came back `inconclusive-short-batches`. Written down before
any replacement: a launch is replaced when its own report records a
one-minute load of 5 or more before or after it, or is invalid. That keeps
`api` 01 to 03 and `nd` 01 and 02, whatever their results, and replaces
`api` 04 to 12 and `nd` 03 to 12 by one fresh launch each. A replacement
waits until no other benchmark runs and the load is below 5, and is itself
replaced once under the same rule.

Second result, December 22, 17:41 to 21:22, with all 19 replacements kept
at their first launch and loads of 1.4 to 3.4: `api --extension nd` is
still a confirmed slowdown, 3.19% with [2.44%, 3.95%]. `api` is
`inconclusive` with [-0.90%, 3.04%]: eleven launches lie between -1.04% and
1.87%, and the first, kept under the rule, gave 11.07% at a load of 1.8.
Without `nd` the hook is never called.

**The bound is not met, so slice 6 does not start.** The set lookup took
the cost from 4.46% to 3.19%. What remains is one more generator between
the tokens and the extension for every Go token, which this hook cannot
avoid. The optimized hook gives the same results as `d8671160` for all
85,833 functions of the slice 4 corpus, passes the full suite (5,111
passed, 6 skipped) and `make`, and is kept on the story branch.

Screening only, two launches at loads of 1.9 and 2.8: the merged PR head
with `nd` against master gave [-3.52%, -1.78%] and [-2.59%, -1.45%]. That
is the PR's own design, the remaining route this slice names. It needs a
human decision, because it reverses this plan's first Current decision.

Not tried: binding `_HEADER_MARKERS` to a local in `_if_header`, as
`_statements` does with its set. It touches header tokens only.

Timing reports are in the execution checkout's
`.planning/evidence/pr-820/timing/`.

### 8. Give users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: Lizard on master gives the seed's key examples, and PR #820 is
merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion and master. If the head moved, merge it
   again and repeat the proof of slices 5 to 7 that the movement affects.
2. Run the full checks below on the final candidate.
3. Landing is Story Wrap Up's: it integrates the story branch into master
   under the authority the execution started with. Confirm there that
   GitHub shows #820 merged and that the seed's key examples hold through
   `analyze_file` on updated master.
4. A comment on #820 needs the developer's authorization. Without it,
   report the comment as pending.

Proof: the full checks on the final candidate here. The examples on the
landed revision and its hosted checks belong to Story Wrap Up.

Observed December 23: the PR head is still `c0dfe77f` and master
`ab65043f`, with no new discussion on #820. The story branch at `0fbff729`
merged with that master, tree `57dd27b6`, gives 5,394 passed and 6 skipped,
`make` exits 0, and every key example of the seed has its value there.

## Execution complete

Product advice: no correction is planned. The landed design is the PR's,
and the review found no difference from master outside nesting depth. For
the backlog, each supported by this execution's evidence:

- A Go identifier named `def` or `try` opens a nesting level, on master
  too. `def := g()` with two later uses gives 3. This is a defect with no
  story.
- `for` headers are the largest remainder for Go nesting depth: 6,227
  functions of the Go 1.23.4 standard library have a header with two
  semicolons. Successive `case` clauses still stack a level each.
- A brace inside brackets after a name in an `if` header still takes the
  level (G1 and `m[key{1, 2}]`). The replacement hook handled it and
  cost 3.19% with `nd`.
- The `nesting_depth_tokens` hook costs one generator step per token. For
  Go that alone exceeded 3% with `nd`. Kotlin uses the same hook.
- Go now has two reader hooks into the nesting depth extension's world,
  and holds the open `if` header in four places. A consolidation needs its
  own timing.
- A custom `token_class` for the Go tokenizer must now give strings. A
  subclass of `str` works as before.

The process review is deferred into wrap-up.

## Story obligations

### G1. A brace inside brackets after a name still takes the level
Reported: slice 5 — "`func w(y bool){ if x := f[struct{}](); x { if y { p() } } }` gives 1, as on master."
Story clause: "braces inside parentheses or brackets, such as a literal passed to a call."
Disposition: excluded "A named literal inside an index in the condition, such as"

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testGo*.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Replanned December 23 for the remaining work after the developer chose the
PR's design. Slice-plan refinement was not needed: one adoption, two
measurements that repeat known procedures on the adopted design, and the
landing. Eight slices in all. Settled before writing, on December 23:

| Consuming operation | Result |
| --- | --- |
| `gh pr view 820` | Head `c0dfe77f`, a merge of master `aec7743f` into `dc7e6542` by the contributor. Open, mergeable, maintainer edits allowed, checks pass with web skipped. |
| `git merge-tree` of that head into the story branch | One conflict, `lizard_languages/go.py`. |
| The PR head's tree with the story branch's three Go test files added | `testGo.py` and the two nesting depth files give 54 passed: the PR's 29 and the 25 of slices 1 to 3. |
| Line counts at the PR head | `lizardnd.py` 191, `go.py` 226, `go_function.py` 160, `testGo.py` 445. |

One concern remains: the PR's cost is known from two screening launches
against an older master only. Slice 7 bounds it and stops slice 8 on
failure.
