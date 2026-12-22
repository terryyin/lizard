# Decide recursion from the receiver in PHP, Groovy, Kotlin and Lua

**Identity:** SEED-091#pr-729-receiver-recursion

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-729-receiver-recursion)
and [PR #729](https://github.com/terryyin/lizard/pull/729) at
`9c4504f5129f104b9e693c7cdf3c0b5fc66a448d`.

## Goal and scope

With `-Ecognitive`, a method that calls itself on its own receiver gets the
recursion point in PHP, Groovy, Kotlin and Lua, and a same-named call on
another object gets none. The counter's existing receiver check decides it,
then PR #729 is resolved. Receivers in parentheses, Lua calls through the
table name, static PHP calls and `function M:e()` are out, as the story lists.

## Current decisions

- The existing owner is `_arm_word`, in `lizard_ext/cognitive_lookahead.py`
  since slice 1. It already reads the token before a member operator and compares it with
  `_SELF_REFERENCES`. Extend that check and add no second one. Add no state
  to the counter, the shared context or the readers.
- The tokens are already there. PHP gives `$this` and `?->` as single tokens,
  Groovy gives `?.` and `*.`, and Kotlin gives `this?` and `this!!`. Each is
  declared on its own language's profile. JavaScript has `$this` as an
  ordinary variable, and Swift, Dart and Ruby also tokenize `this?`.
- Groovy's `?.` is a member operator on its profile. The planned
  `optional_chaining` exempts receivers that end in `)`, so
  `getProvider(f)?.via()` would keep its false point.
- Lua's `:` is a member operator only for Lua. Declare it on Lua's profile.
  Do not test the language name in the counter, and do not add `:` to the
  shared `_MEMBER_ACCESS`, where it would catch ternaries and labels.
- Lua's `self` is the current object only in a function whose first parameter
  is `self`, as the story's two forms are. In a closure without it, `self`
  belongs to the enclosing method, and `on_detach = function()
  self:on_detach() end` is no recursion. Declare this on Lua's profile too and
  read the parameters the function already has. This replaces the premise that
  the receiver token alone decides. Neovim `b3098850` showed it on December
  22: the PR changes `skip` in `_watchdirs.lua:187` and `on_detach` and
  `on_changedtree` in `treesitter/highlighter.lua` from 1 to 0, and the
  token-only rule would keep 1.
- `function M.f(self)` is named `M.f`. Compare a called name with the part
  after the last `.`, in the same comparison that now uses
  `unqualified_name`.
- `cognitive_counter.py` has 269 lines, over the 250-line check. Slice 1
  moves the judgments that wait for the next token out of it:
  `_arm_word`, `_is_structure` and `_resolve_pending`, about 50 lines. They
  are one responsibility, and `_Counter` inherits them. The callers in
  `cognitive_actions.py`, `cognitive_brace.py`, `cognitive_indent.py` and
  the override in `cognitive_c_family.py` do not change.
- `testCognitiveComplexity.py` has 1,799 lines. Put the new tests in their
  own file, `test/test_extensions/testCognitiveReceiverRecursion.py`, like
  the other cognitive topic files. Port the PR's tests that fit the scope.
- Deliver as a replacement from master with the contributor as co-author.
  The PR's branch allows maintainer edits, but almost none of its production
  code stays.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge, close or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  No North Star topic exists for this work.

## Decisive premises

Observed December 21 under Nix Python 3.9.11 in this checkout at master
`bcb64b4e`, in an export of the PR head `9c4504f5`, and with a scratch
change in this checkout that was reverted. The scratch change added `?->`
and `*.` to `_MEMBER_ACCESS`, added `$this`, `this?` and `this!!` to
`_SELF_REFERENCES`, set `optional_chaining` for Groovy, treated `:` as a
member operator for Lua and compared the last dotted part of the name.

| Consuming operation | Result |
| --- | --- |
| `FileAnalyzer(get_extensions(['cognitive']))` on the seed's examples, master | Gives the master values the seed states: PHP `refresh` 1 and `run` 1, Groovy `g` and `h` 1, Kotlin `i` and `l` 0, Lua `M.d` 0 and `f` with `o:f()` 1. |
| The same call with the scratch change | Gives every value under Key examples. `($this)->grp()` stays 0 and `M:g()` drops to 0, as the story allows. `self.w(self)` in `function M.w(self)` becomes 1. |
| The same call on the PR head | Equal to the scratch change on every key example. It differs on `($this)->grp()` 1, `M:g()` 1 and `self.w(self)` 0. |
| `reader.generate_tokens` for PHP, Groovy, Kotlin and Lua | `$this`, `?->`, `?.`, `*.`, `this?` and `this!!` are single tokens. Lua gives `self`, `:`, `b`. |
| `python -m pytest test` with the scratch change | 4,970 passed, 6 skipped. No existing test reads the changed values. |
| `paired_benchmark.py --help` | Offers `api` and `cli` workloads with `--extension`. |
| `gh pr view 729` | Open, maintainer edits allowed, checks pass with web skipped. |

**Open: the corpus comparison.** No Groovy, Kotlin or Lua corpus is frozen
on this host. Slice 3 builds them and is the first run of the scratch rule
on real code.

**Open: the cost.** Nothing was timed. The change adds no work per token:
the check runs only on a word that matches the function's name. Slice 4
settles it.

## Ordered slices

### 1. Move next-token judgments out of the counter

Type: Structure

Status: done

Move `_arm_word`, `_is_structure` and `_resolve_pending` from
`cognitive_counter.py` into their own module as a base of `_Counter`. No
result changes. This brings the file under 250 lines before slice 2 edits
the receiver check.

Proof: `python -m pytest test/test_extensions` passes unchanged, and
`wc -l` gives fewer than 250 lines for both files.

Observed December 22: 469 extension tests and the full suite (5,017 passed, 6
skipped) pass with no test changed. The files have 228 and 58 lines.

### 2. Count a call on the method's own receiver, and no other

Type: Behavior

Status: done

Behavior: Given a PHP, Groovy, Kotlin or Lua method that calls its own name
through a member operator, when Lizard analyzes it with `cognitive`, the
call adds one point if the token before the operator names the current
object and nothing otherwise.

One rule serves the four languages: the receiver token decides. The
languages differ only in data, which are the receiver tokens, the member
operators and Lua's declared `self`.

Proof: the seed's key examples as tests in
`testCognitiveReceiverRecursion.py`, through `analyze_file` with the
cognitive extension. They discriminate: master gives a different value for
at least one function in each language. Include the cases that keep their
value, so the rule is not simply inverted, and the Lua closure without a
`self` parameter, which has 0: `$this?->opt()` 1, Groovy
`this?.k()` 1, Kotlin `o?.j()` 0 and Lua `path:find()` 0. Then the full
suite.

Observed December 22: the new tests failed 10 of 18 on slice 1's code, in all
four languages, and pass now. The full suite gives 5,035 passed, 6 skipped.
The last part of a dotted name matches only in Lua and only after a member
operator, so a bare `find()` in `M.find` and Ruby's `self.run` keep 0.
`conn.self:r()` in `function M.r(self, conn)` gives 1, because the check sees
one token before the operator. The PR gives 0. No corpus file shows it.

### 3. Explain every difference from the PR on real code

Type: Behavior

Status: done

Behavior: Given the slice 2 candidate and the PR head, when both analyze
the same PHP, Groovy, Kotlin and Lua files with `cognitive`, every function
whose result differs is a receiver in parentheses, a Lua call through the
table name or a Lua `self.f(self)` call. Names, lines and CCN are equal.

1. Freeze one corpus per language outside the checkout: PHP-Parser `lib/`,
   Neovim `runtime/lua/`, a Kotlin project and a Groovy project of a few
   hundred files each. Record each revision.
2. Analyze each with master, the candidate and the PR head, and list the
   functions that differ between the candidate and the PR, and between the
   candidate and master.

This is the probe for the open corpus premise. A difference outside the
three kinds stops slice 5 and changes slice 2. So does a candidate change
from master that is not a receiver call.

Proof: the list of differing functions with the kind of each, kept as
[local evidence](../../../.agents/skills/lizard-process-pr/SKILL.md#keep-evidence-local).

Observed December 22 on 3,203 files and 29,441 functions: PHP-Parser
`de4244d3` `lib/` (271 files), Neovim `b3098850` `runtime/lua/` (167),
kotlinx.coroutines `c4b492a7` (1,060) and Nextflow `01ff763d` (1,705).

- Candidate against the PR head: no function differs because of a receiver.
  `ConstExprEvaluator::evaluateBinaryOp` differs by 2 in CCN and in cognitive
  complexity, because the PR's base lacks master's PHP word operators. None of
  the three excluded kinds shows up in these files.
- Candidate against master: 43 functions differ, each in a call to its own
  name through a receiver. 29 Groovy and 8 Lua functions lose a point for a
  call on another object, and 6 PHP functions gain one for `$this->`. Names,
  lines and CCN are equal. No Kotlin result changes.
- 3,848 files in C, Go, Java, JavaScript, Python, Ruby, shell and TypeScript,
  with 44,675 functions, are identical to master.

### 4. Show that cognitive analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the candidate and current master, when Lizard runs with
`cognitive` through the API or the CLI, the paired 95% upper slowdown bound
is below 3%.

Run 12 fresh launches each of `api --extension cognitive` on the four
corpora of slice 3 together and `cli --extension cognitive` on the same
files plus Lizard's own packages, in rotation, with a new `--out` each.

This is the probe for the open cost premise. If a bound is not met, slice 5
does not start. Look first at the name comparison in `_arm_word`, and
repeat slice 2's proof after any change.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 24
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because several sibling stories need this host for timing.
On a busy host, defer this slice.

Observed December 22, candidate `3c7b5337` against master `3098af7b`, 12
launches each, limit 3%: `api` 0.62% with 95% interval [-0.32%, 1.58%] and
`cli` -0.15% with [-1.10%, 0.82%]. Both pass. The corpus is a fixed sample of
the slice 3 files (468 files, 91,000 lines), plus Lizard's packages for
`cli`, so that a launch takes about two minutes. By a rule fixed before the
first launch, launches start below load 4 and are repeated when the load
passes 6. 9 `api` and 4 `cli` launches were repeated for that. A first
`cli` set stopped at setup on two PNG files in the corpus and measured nothing.

`make` passes on the same code: 5,035 tests passed, 6 skipped, and pycodestyle
is clean.

### 5. Give users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: Lizard on master gives the seed's key examples. PR #729 is closed
in favor of the replacement, with the reason and the three kinds of
difference stated, or stays open with a reproducible reason.

1. Refresh the PR head, discussion and master. If the head moved, repeat
   slice 3 against it.
2. Run the full checks below on the final candidate. Land the replacement
   with the contributor as co-author once landing is authorized.
3. Comment on and close #729 once that is authorized.
4. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: those examples on the landed revision, and passing hosted checks on
it.

Observed December 22, with the developer's authorization: landed on master as
`a5cb6dfb`, merged with the Kotlin expression-body work of PR #770. That tree
passed 5,086 tests and kept the same 43 differences from master as slice 3.
The key examples give the story's values on the landed revision, and its
hosted checks passed. #729 was still at `9c4504f5` with no discussion. It is
closed with [the reason and the differences](https://github.com/terryyin/lizard/pull/729#issuecomment-7939296851).

## Verification

```sh
nix develop -c python -m pytest -q test/test_extensions
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: one structure move, one rule, two
measurements and one PR decision, each with its own proof. Two concerns
remain, the open corpus premise and the open cost premise. Slices 3 and 4
bound them, and each stops slice 5 on failure.

## Execution complete

Product advice: no change. The four languages follow one receiver rule and #729
is resolved. The known gap, Lua `conn.self:f()`, appeared in no corpus file and
needs no story.
