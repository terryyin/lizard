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

- Deliver as a replacement from master with the contributor as co-author.
  The seed allows either route, and the PR's branch allows maintainer edits.
  The replacement is chosen for three reasons, each observed on December 22.
  It changes only `lizard_languages/go.py`, about 65 lines, where the PR
  adds 131 production lines in three files. It leaves the Go tokenizer and
  its pattern alone, so nothing can move for Go analysis without `-END`. It
  uses the hook the nesting depth extension already has.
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

### 5. Show that Go analysis stays fast enough

Type: Behavior

Status: planned

Behavior: Given the candidate and current master, when Lizard analyzes Go
through the API, with and without `nd`, the paired 95% upper slowdown bound
is strictly below 3%.

Run 12 fresh launches each of `api` and `api --extension nd` on the slice 4
corpus, in rotation, with a new `--out` each. Write the two comparisons and
the count down before the first launch.

This is the probe for the open cost premise. If the `nd` bound is not met,
slice 6 does not start. Look first at the comparisons the hook makes on
every token: one set lookup can replace them. Repeat the proof of slices 1
to 4 after any change. If the bound still fails, stop and report: the
remaining route is the PR's branch, which keeps its own design.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 24
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because several sibling stories need this host for timing.
On a busy host, defer this slice.

### 6. Give users the result and the contributor a decision

Type: Behavior

Status: planned

Behavior: Lizard on master gives the seed's key examples. PR #820 is closed
in favor of the replacement, with the reason and the differences stated, or
stays open with a reproducible reason.

1. Refresh the PR head, discussion and master. If the head moved, repeat
   slice 4 against it.
2. Run the full checks below on the final candidate. Land the replacement
   with the contributor as co-author once landing is authorized.
3. Comment on and close #820 once that is authorized.
4. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: those examples on the landed revision, and passing hosted checks on
it.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testGoNestingDepth.py test/test_languages/testGo.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: three behaviors with one hook and one
rule for the header, two measurements and one PR decision, each with its
own proof. Two concerns remain, the open corpus premise and the open cost
premise. Slices 4 and 5 bound them, and each stops slice 6 on failure.
