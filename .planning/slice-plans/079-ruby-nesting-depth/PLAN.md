# End Ruby nesting depth at statement and block boundaries

**Identity:** SEED-091#pr-781-ruby-nesting-depth

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-781-ruby-nesting-depth)
and [PR #781](https://github.com/terryyin/lizard/pull/781) at
`063039c01f09ff5a6c07ea3b1db543570b0c10bc`.

## Goal and scope

With `-END`, a Ruby function's nesting depth ends where each statement and
block ends. Only nesting depth moves, Lua results stay identical, and Ruby
and Lua analysis stays within the 3% bound against master. Then PR #781 is
resolved. `unless` and `until` blocks as levels, Lua nesting depth and
parameter lists that end early are out, as the story lists.

## Current decisions

- Take the contributor's change. The Ruby reader owns its depth through
  `_Nesting` and the parser's block states, and `lizardnd.py` hands Ruby
  over when the reader has `track_nesting_depth`. Add no second counter.
- Three files this work edits are over the 250-line check or would pass it.
  - `lizard_ext/lizardnd.py` has 375 lines. Slice 1 moves the nesting-depth
    context out: the expression frames, `NDFileInfoAddition`, the patch
    helpers and `_init_nesting_depth_data`, lines 141 to 375. The extension
    class and its token loop stay. `lizard_ext/lizardns.py` imports
    `patch_append_method`, and 17 test files import only `LizardExtension`.
  - `lizard_languages/rubylike.py` has 256 lines, and 332 with the PR.
    Slice 2 moves the states that define a method into a base class of
    `RubylikeStateMachine` in their own module: `_def`, `_it`,
    `_it_example`, `_def_continue`, `_touches_name`, `_def_body`,
    `_end_def`, `_endless`, `_endless_value`, `_endless_loop`,
    `_def_class_method` and `_def_parameters`, about 118 lines.
    `LuaStateMachine` inherits them as before.
  - `test/test_languages/testRubyControlFlow.py` has 137 lines, and 540
    with the PR. Slice 3 puts the PR's tests in new topic files, each under
    250 lines, and leaves this file as it is on master.
- `lizard_languages/ruby.py` goes from 171 to 241 lines in slice 3. Slice 4
  moves its nesting class out.
- The PR changes six of the methods slice 2 moves. In slice 3, merge the PR
  head and resolve `rubylike.py` by taking the PR's text of each moved
  method into the new module. This keeps the contributor's history.
- Tests go through `analyze_file` or `FileAnalyzer`, or configure the
  reader as `testTypeScriptReaderDispatch.py` does. No test imports the
  private `_Nesting`. `test_parser_accepts_a_counter_set_before_analysis`
  does, for a path the PR itself calls unsupported, so it goes, and no
  other case is removed as covered elsewhere.
- `_STATE_TOKENS` in `RubylikeStateMachine` repeats the tokens that
  `_state_global` acts on. `LuaStateMachine` already does the same on
  master. Keep it unless slice 6 passes without it.
- Deliver on a branch that merges the PR head, to the contributor's branch
  or as a replacement that credits the contributor. Follow the
  [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge, close or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  No North Star topic exists for this work.

## Decisive premises

Observed December 22 under Nix Python 3.9.11, in this checkout at master
`13a4011c` and in a scratch worktree holding the merge of `063039c0` into
master `3098af7b`. Production code is the same at both master revisions.

| Consuming operation | Result |
| --- | --- |
| `FileAnalyzer(get_extensions(['nd']))` on the seed's key examples, master | `render` 2, `delay` 2, `retry_limit` 2, three modifiers 2, block with `if` 2, `begin`/`rescue` 3, `elsif` chain then ternary 2, nested `if`/`while`/`if` 3. |
| The same call on the merge | `render` 1, `delay` 1, `retry_limit` 2, modifiers 1, block 1, `begin`/`rescue` 1, `elsif` chain 1, nested 3, `rendered_jobs` 2. |
| `lizard.py -END -N1` on `render` alone | Master prints one warning. The merge prints none. |
| The PR's tests against master code, without the `_Nesting` import | 9 fail and 24 pass. Seven of the eleven depth tests fail, so they discriminate. The four that pass, and six of the eight configuration tests, are controls. |
| `python -m pytest` in the merge | 5,037 passed, 6 skipped. |
| `git merge` of `063039c0` into `3098af7b` | Clean. After slice 2 it will conflict in `rubylike.py`, as decided above. |
| Master and the merge on 97 Ruby and 33 Lua files of `~/.cache/lizard-SEED-091-merged-batch/corpus`, with no extension, `nd`, `ns` and both | 16 Ruby functions change depth, each a correction. Names, lines, NLOC, CCN, tokens, parameter counts and nested structures are equal. Lua is equal. |
| `paired_benchmark.py --workload api --extension nd` with master and the merge | Runs and reports. On a host with load 3.6 the two Ruby launches gave [-3.23%, 10.09%] and [-0.29%, 11.24%], the second with short batches. |
| `wc -l` and `grep -n` on the two files that slices 1 and 2 split | `lizardnd.py` lines 141 to 375 are 235 lines and leave 140. `rubylike.py` lines 88 to 205 are 118 lines and leave 138. Each half fits under 250 with its imports, and the second still does with the PR's 76 added lines spread over both. |
| `gh pr view 781` | Open, maintainer edits allowed, checks pass with web skipped. |

**Real code, checked early on December 22.** The merge of `063039c0` into
master `f740f34d` was compared with master on 326 Ruby files of Action Pack,
Active Model and Jekyll, 1,125 other Rails library files and 167 Neovim Lua
files. Only Ruby depths moved, 1,176 of 16,219, and Lua was equal. Ruby's own
parser, Prism, gave a reference depth for 16,127 of the functions: 14,954
agree on master and 16,084 on the merge. Of the changes, 1,131 are exact, 12
come closer, 31 have no single matching `def` in the tree, and two are not
corrections. `format_url` in Jekyll goes from 2
to 3 and `apply_form_for_options!` in Rails from 1 to 2, where the tree gives
1. Both hold sibling ternaries in the arguments of one call. Master counts
such siblings as nested too, but there the `}` of an interpolation closed
some of them. Slice 4 corrects this. Slice 5 repeats the comparison.

**The cost** is within the bound, as slice 6 records. Without `-END` the merge adds
one check per state change and none per token. With `-END` it replaces the
extension's token loop with the reader's handler.

## Ordered slices

### 1. Move the nesting-depth context out of the extension module

Type: Structure

Status: done

Move the expression frames, `NDFileInfoAddition`, the patch helpers and
`_init_nesting_depth_data` from `lizard_ext/lizardnd.py` into their own
module, which `lizardnd.py` imports so that the patches still apply when the
extension loads. No result changes. This brings the file under 250 lines
before slice 3 adds the reader hand-over to it.

Proof: `python -m pytest` passes unchanged, and `wc -l` gives fewer than 250
lines for both files.

Result: the context is in `lizard_ext/nesting_depth_context.py`, 243 lines,
and `lizardnd.py` has 139. The moved text differs only in the now public
`open_expression_brace`. The full suite passed, 5,086 with 6 skipped.

### 2. Move the method-definition states out of the shared parser

Type: Structure

Status: done

Move the twelve states listed under Current decisions from
`lizard_languages/rubylike.py` into a base class of `RubylikeStateMachine`
in a new module. No result changes for Ruby or Lua. This leaves room for
the block and statement tracking that slice 3 adds to the parser.

Proof: `python -m pytest test/test_languages` passes unchanged, and `wc -l`
gives fewer than 250 lines for both files.

Result: `RubylikeFunctionStates` in `rubylike_function_states.py`, 152 lines,
holds the twelve states verbatim, with `_ends_value`. `rubylike.py` has 120.
The language tests passed, 3,827 with 4 skipped.

### 3. End each Ruby level with its statement or block

Type: Behavior

Status: done

Behavior: Given Ruby code with sequential conditions, modifiers, blocks,
`begin`/`rescue` or parameter defaults, when Lizard analyzes it with `nd`,
each level ends with its block, statement, default or header, and a
modifier covers the expression before it.

One rule serves the examples: the parser opens a level with a block and
closes it with that block, and a statement boundary ends what the statement
opened.

1. Merge `063039c0` and resolve as decided above.
2. Put the PR's depth tests and configuration tests in new topic files.
3. Check `wc -l` for every file in the diff.

Proof: the seed's key examples as tests through `FileAnalyzer` with `nd`,
taken from the PR where it has them and added where it does not, including
`-END -N1` on `render` through the CLI. Seven of the PR's depth tests fail
on master. Keep the controls that hold their value: nested
`if`/`while`/`if` 3 and `retry_limit` 2. Then the full suite.

Result: `063039c0` is merged. The new tests are in
`testRubyNestingDepth.py`, `...Headers.py`, `...Sequences.py` and
`testRubyReaderConfiguration.py`. On master 13 of the 25 fail, seven of them
the PR's depth tests. The full suite passed, 5,111 with 6 skipped, and the
corpus results equal those of the scratch merge. The PR's `next` override is
gone: it added a call to every state change of Ruby and Lua without `nd`.
`track_nesting_depth` replaces the global state of a tracking parser instead.

### 4. End a condition with its argument or bracket

Type: Behavior

Status: done

Behavior: Given one Ruby statement with several ternaries or modifiers in
separate arguments or brackets, when Lizard analyzes it with `nd`, they are
siblings. A condition inside another one still nests, and a modifier still
covers everything before it in its bracket or statement.

| Statement | Depth | Before |
| --- | --- | --- |
| `f(a ? 1 : 2, b ? 3 : 4)` | 1 | 2 |
| `[(x if a), (y if b)]` | 1 | 2 |
| `f(a ? 1 : 2) + g(b ? 3 : 4)` | 1 | 2 |
| `h = {a: b ? 1 : 2, c: d ? 3 : 4}` | 1 | 2 |
| `x ? f(a, b ? 1 : 2) : 3` | 2 | 2 |
| `f(a ? 1 : 2, b ? 3 : 4) if c` | 2 | 3 |

The nesting block already holds a statement's conditions. Let it hold them
per bracket, starting at the first condition, so that statements without one
read no more tokens. `ruby.py` would pass 250 lines, so the nesting class
moves to its own module first. This is the correction for the two changes
named under Decisive premises.

Proof: the table as tests through `FileAnalyzer` with `nd`, the tests of
slice 3 unchanged, and no function on the frozen Ruby files further from the
syntax tree than on master.

Result: `RubyNesting` in `ruby_nesting.py`, 116 lines, holds a statement's
conditions in groups, and `ruby.py` has 177. The 26 cases are in
`testRubyNestingDepthSiblings.py`; 18 failed before the change. The full
suite passed, 5,137 with 6 skipped. On the frozen Ruby files 16,098 of 16,127
functions equal the syntax tree, no function is further from it than on
master, and none moved further than after slice 3.

### 5. Show that only depth moves on real Ruby and Lua code

Type: Behavior

Status: done

Behavior: Given master and the slice 4 candidate, when both analyze the
same real Ruby and Lua files with no extension, `nd`, `ns` and both, every
difference is a Ruby nesting depth, and every sampled change is a
correction. Lua results are equal.

1. Freeze a Ruby corpus outside the checkout from Rails and Jekyll, a few
   hundred files, and a Lua corpus from Neovim `runtime/lua/`. Record each
   revision.
2. Compare function names, line ranges, NLOC, CCN, tokens, parameter
   counts, nesting depth and nested structures.
3. Read at least 30 depth changes, with every increase among them.

This is the probe for the open real-code premise. A difference other than
Ruby depth, or a change that is not a correction, stops slice 7 and changes
slice 4.

Proof: the counts and the list of read changes with a verdict for each,
kept as [local evidence](../../../.agents/skills/lizard-process-pr/SKILL.md#keep-evidence-local).

Result, for `9bac8bb2` against master `f740f34d`: with `none`, `nd`, `ns` and
`nd+ns`, only Ruby nesting depth moves, in 1,185 of 16,219 functions, the same
ones with `nd` and `nd+ns`. All 4,064 Lua functions are equal. Every change is
judged against the syntax tree and not only a sample: 1,144 are exact, 10 come
closer and none is worse. The other 31 sit where master already misreads a
heredoc or a regular expression, so no `def` has their lines. All 31 go down,
and reading them showed each to be nearer the code. The corpus is 326 Ruby
files of Action Pack and Active Model (rails `45d82717`) and Jekyll
(`97c3bdc8`), 1,125 files of six other Rails libraries, and 167 Lua files of
Neovim (`361fa347`), kept with the scripts in
`~/.cache/lizard-SEED-091-ruby-nd`.

### 6. Show that Ruby and Lua analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the candidate and current master, when Lizard analyzes Ruby
through the API with and without `nd`, and Lua without it, each paired 95%
upper slowdown bound is below 3%.

Run 12 fresh launches each of `api` on the Ruby corpus of slice 5, `api
--extension nd` on it and `api` on the Lua corpus, in rotation, with a new
`--out` each. Write down the three comparisons and the count before the
first launch.

This is the probe for the open cost premise. If a bound is not met, slice 7
does not start. Profile the candidate, look first at
`_global_with_nesting`, and repeat the proofs of slices 3 to 5 after any
change.

Proof: `combine_launches.py` reports `passes` for the three comparisons
under the [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 36
launches of a minute or more. Check `uptime`, `pmset -g batt` and other
Lizard sessions, because several sibling stories need this host for timing.
On a busy host, defer this slice.

Result: `passes` for all three, for `9bac8bb2` against `f740f34d`, 12
launches each and all kept. Another job ran during a few of them.

| Comparison | Mean | 95% interval |
| --- | --- | --- |
| Ruby | +0.80% | [-0.21%, 1.83%] |
| Ruby with `nd` | +1.85% | [1.15%, 2.56%] |
| Lua | +0.91% | [0.03%, 1.79%] |

### 7. Give users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: Lizard on master gives the seed's key examples. PR #781 is merged,
or closed in favor of a replacement that credits the contributor, with the
corrections stated, or stays open with a reproducible reason.

1. Refresh the PR head, discussion and master. If the head moved, repeat
   slices 3 to 5 against it.
2. Run the full checks below on the final candidate. Land it once landing
   is authorized.
3. Comment on #781, and close it if it was replaced, once that is
   authorized.
4. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: those examples on the landed revision, and passing hosted checks on
it.

Result, with the developer's authorization on December 22: landed on master
as `6bc03abd`. Its production code and tests equal those of `9bac8bb2`, whose
full checks passed with 5,137 tests. The key examples give the story's values
on the landed revision and its hosted checks passed. #781 was still at
`063039c0` without discussion. The landing merged it with the contributor's
commits, and [a comment](https://github.com/terryyin/lizard/pull/781#issuecomment-7942401636)
states the corrections.

## Execution complete

Product advice: no correction to this work is needed. One existing defect is
worth a story of its own: a modifier `if` before an `end` on the same line,
as in `jobs.each do |job| job.run if job.ready? end`, hides that `end`, so
the function around it is missing from the results. Master did so before this
work, with and without `nd`.

## Story obligations

### G1. A ternary on a command call with a `do` block
Reported: slice 4 — "`log a ? 1 : 2, m.each do |p| x end ? 1 : 2` now gives 1, where HEAD and the tree give 2."
Story clause: "warns about real nesting and not about sequential conditions"
Disposition: no user cost "warns about real nesting and not about sequential conditions": the shape is a ternary on a whole command call without parentheses, whose arguments hold another ternary and which takes a `do` block. Generated code found it. None of the 16,127 functions compared in Rails and Jekyll has it.

### G2. Siblings around an `unless` modifier
Reported: slice 4 — "`f(a ? 1 : 2) unless b ? 3 : 4` gives 2 where the tree gives 1, because nothing ends the earlier conditions at `unless`."
Story clause: "A level ends with its block, statement, parameter default or header."
Disposition: no user cost "A level ends with its block, statement, parameter default or header.": the level ends with its statement, as the story promises, and master also gives 2. None of the 16,127 functions compared has it.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: two moves that make room, two rules,
two measurements and one PR decision, each with its own proof. Two concerns
remained, the real-code premise and the cost premise. Slices 5 and 6
bound them, and each stops slice 7 on failure. Slice 3 carries a merge with
six methods to resolve by hand, which may take it near its 15 minutes.
