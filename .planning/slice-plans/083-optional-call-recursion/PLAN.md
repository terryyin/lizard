# Tell optional recursion from a call to a parameter of the same name in JavaScript

**Identity:** SEED-091#pr-774-optional-recursion

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-774-optional-recursion)
and [PR #774](https://github.com/terryyin/lizard/pull/774) at
`b7af4392af2c3fe9fd306ae40da001aa9e1c7017`.

## Goal and scope

In JavaScript and TypeScript, `name?.()` adds a cognitive recursion point when
it calls the enclosing function, and none when a parameter or local binding
hides the name. The change costs less than 3% in every measured workload.
Then #774 is merged or replaced.

Out, as the story's scope limits say: bare calls to a hidden name, optional
self-calls in arrow functions, a local class of the same name, and
`name?.<T>()`.

## Current decisions

- Master contains the #845 story since `0bc0ea1e`. Its record is at
  `3eb8844b6e470bb641b5677e5b09a5b82c09ba3c:.planning/seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn`.
  Every slice starts from a master that contains it.
- At the start, read the PR head again. If it is not `b7af4392`, review the
  new commits before slice 3.
- Before slice 3, review the PR's own changes to `lizard_ext/` and
  `lizard_languages/` under the
  [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md). No review
  of ours has read the commits after `dbcb0430`. Read the diff of the head
  against its merge base with master, and not the commit list, which carries
  several merges of master. A defect goes to slice 5.
- Merge the PR head into the story branch with a merge commit, so that the
  contributor's commits reach master and GitHub records #774 as merged.
  Corrections after the merge are commits on the story branch.
- The reader does its binding work only when the cognitive counter has set
  `context.bare_recursive_functions`, as it already does for
  `context.cognitive_formals_end`. Keep that gate. It is what keeps the cost
  out of runs without the extension.
- The bound is measured on the retained corpus
  `~/.cache/lizard-SEED-091-merged-batch/corpus/{js,ts}` (439 and 349 files),
  with its `corpus.sha256`.
- Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 24 under Nix Python 3.9. Master is `dc76a016`. The
candidate is the tree of `git merge-tree --write-tree dc76a016 b7af4392`,
extracted outside the checkout.

| Consuming operation | Result |
| --- | --- |
| `git merge-tree --write-tree dc76a016 b7af4392` | No conflict. |
| `git merge-tree --write-tree 0bc0ea1e b7af4392`, where `0bc0ea1e` is master with #845 | Conflicts in `typescript_declarations.py` and `typescript_preprocess.py` only. Slice 3 repeats this on the master it starts from. |
| `python -m pytest -q` on the candidate | 5417 passed, 6 skipped. |
| `python -m pytest -q test/test_extensions/testCognitiveComplexity.py -k TestCognitiveOptionalRecursion` with the PR's test file over master's tree | 12 failed, 11 passed. On the candidate, 23 passed. |
| `FileAnalyzer(get_extensions([cognitive])).analyze_source_code` on the story's five examples | Master: 1, 1, 1, 1, 0. Candidate: 2, 2, 1, 1, 0. |
| The same on the four forms in the story's scope limits | Bare call to a hidden parameter: 2 and 2. Arrow with `run?.(n)`: 0 and 0. `class run {}` before `run?.(n)`: 0 and 1. `run?.<T>(n)`: 0 and 0. |
| `paired_benchmark.py --workload api` on `corpus/js` and `corpus/ts`, master against candidate, one launch each | `bound-not-met` with intervals of +0.67% to +9.61% and -7.42% to +5.99%. The load average rose from 4.1 to 9.8 during them, so they say nothing. |
| `gh pr view 774` | Head `b7af4392`, merge state clean, hosted checks green, maintainer can modify. |
| `wc -l` on master and on the candidate | `javascript_functions.py` 509 and 520. `javascript_bindings.py` 216 and 320. `typescript_states.py` 249 and 254. `typescript_preprocess.py` 253 and 266. `typescript_declarations.py` 265 and 270. `typescript_type_lookahead.py` 200 and 218. `testCognitiveComplexity.py` 2175 and 2487. |
| `wc -l` on master with #845 at `0bc0ea1e` | `javascript_functions.py` 509, untouched. `typescript_states.py` 234, `typescript_preprocess.py` 242, `typescript_declarations.py` 220, `typescript_type_lookahead.py` 225. |

**Open: the cost.** No usable measurement of ours exists. The contributor
reports -0.68% (-1.65% to +0.31%) without the extension and +0.07% (-0.50%
to +0.65%) with it, on a mixed corpus. Slice 4 measures it and decides
whether slice 5 runs.

## Reorganization of oversized files

- `lizard_languages/javascript_functions.py`, 509 lines. The PR adds 11 to
  `_function` and `_dec`. The file holds three other concepts that the PR
  does not touch. Slices 1 and 2 move them out before the merge, so the merge
  stays free of conflicts there:
  - Conditional and case label colons: the four colon token classes and their
    instances, `conditional_colon`, `interpolation_tokens`,
    `_without_conditional_types` and `_outer_tokens`. About 105 lines.
    Consumers read these tokens by attribute, and no other module imports
    them. `typescript_declaration_markers.py` has a `_ConditionalColon` of
    its own for type colons; leave it.
  - Signatures and arrows that end or turn out to be expressions:
    `end_expression_before`, `end_signature_before`, `_discard_signature`,
    `_abandon_function`, `_abandon_optimistic_parameter_group`,
    `_end_grouped_function_expression`, `_close_expression_body` and
    `_arrow_function`. About 125 lines.
  - Async parameters and grouped expressions: `_after_possible_async_parameter`,
    `_follows_async_parameter`, `_begin_grouped_async_expression`,
    `_expression_operand` and `_read_grouped_object_method`. About 45 lines.

  Each becomes a mixin or module of its own that `JavaScriptFunctionsMixin`
  inherits or imports, as `JavaScriptBindingsMixin` is today. `_function`,
  `_dec`, `_expecting_func_opening_bracket` and the signature context
  properties stay.
- `lizard_languages/javascript_bindings.py`, 216 lines, 320 after the merge.
  Move what the PR adds for a hidden function name to a module of its own:
  `OptionalCallBinding`, `recursive_var_scope`, `UsingDeclaration`, and the
  mixin methods `recursive_local_scope`, `optional_call_binding`,
  `_read_declarator`, `_record_recursive_local`, `track_recursive_name` and
  `_shadow_recursive_function`. `JavaScriptBindings` keeps reading patterns.
  Slice 3 owns this.
- `lizard_languages/typescript_preprocess.py`, expected near 255 after #845
  and the merge. Move the PR's `using` recognition in `preprocess` (the `tee`
  and the call) into one function beside `starts_using_declaration`. Slice 3
  owns this. `typescript_states.py`, `typescript_declarations.py` and
  `typescript_type_lookahead.py` are expected at 239, 225 and 243. If one of
  these four is over 250 after that, stop and refine slice 3.
  Refined December 24: the merge left `typescript_preprocess.py` at 254, and
  the function for `using` brings `typescript_type_lookahead.py` to 253.
  `_read_type_arguments` moves from there to `typescript_type_arguments.py`,
  which already owns type argument lists.
- `test/test_extensions/testCognitiveComplexity.py`, 2175 lines. Move the
  PR's `TestCognitiveOptionalRecursion` to
  `test/test_extensions/testCognitiveOptionalRecursion.py`. Leave the rest.
  The tests of where a hiding binding ends are in
  `testCognitiveOptionalRecursionScopes.py`, to keep both files small.
  Slice 3 owns this.

## Ordered slices

### 1. Give conditional colons their own module

Type: Structure

Status: done

Structure: Move the conditional and case label colon code out of
`javascript_functions.py`, as decided above. Results do not change. Together
with slice 2 this leaves room for the lines the merge adds in slice 3.

Proof: `nix develop -c python -m pytest test/test_languages test/test_extensions`
passes before and after.

Result: 4682 passed and 4 skipped on the untouched tree and after the move.
The code is in `javascript_conditional_colons.py`, 99 lines.
`javascript_functions.py` has 418.

### 2. Give ended signatures and async parameters their own modules

Type: Structure

Status: done

Structure: Move the other two concepts out of `javascript_functions.py`, as
decided above. Results do not change. Slice 3 then merges into a file with
room for the PR's lines.

Proof: the same command passes before and after. `javascript_functions.py`
is at most 239 lines and each new module at most 250.

Result: 4682 passed and 4 skipped, as before. `javascript_functions.py` has
234 lines, `javascript_ended_signatures.py` 149 and
`javascript_async_parameters.py` 49. `_pop_function_from_stack` moved with
the ended signatures, because it closes the body of the arrow that it ends.
The PR head still conflicts here in one hunk: it adds two attributes under the
class line, which now names the mixins. Slice 3 keeps both.

### 3. Count an optional call to the enclosing function as recursion

Type: Behavior

Status: done

Behavior: Given a function declared or expressed with `function`, when its
body calls `name?.()` and Lizard analyzes the JavaScript, TypeScript or TSX
source with `cognitive`, the function gets one recursion point. It gets none
when a parameter, a pattern, or a `let`, `const`, `var`, `using`, `catch`,
loop or function declaration in scope binds the name. The story's five
examples give 2, 2, 1, 1 and 0. Results without `cognitive` do not move.

Merge the PR head into the story branch and resolve the conflicts with #845.
Then move the hidden name code, the `using` recognition and the test class,
as decided above.

Proof: before the merge, 12 of the PR's 23 tests fail, as in the premises.
After it,
`nix develop -c python -m pytest test/test_extensions test/test_languages`
passes, the five examples give the results above, and every product file
this slice edits is at most 250 lines.

Result: the merge is `202f31f3`, with one conflict each in
`javascript_functions.py`, `typescript_declarations.py` and
`typescript_preprocess.py`, in imports and the class line only. Before it, 12
of the PR's 23 tests failed. After it and the moves, 4706 passed and 4 skipped,
with one new test for the five examples, which the CLI also reports as 2, 2,
1, 1 and 0. The hidden name code is in `javascript_optional_recursion.py`.

### 4. Show unchanged results elsewhere and the cost of each workload

Type: Behavior

Status: done

Behavior: Given master and the story branch, the only result that differs
is one more cognitive point where a function calls itself with `?.`, and the
paired 95% upper slowdown bound of each workload is known.

1. Record `shasum -c corpus.sha256` for `js` and `ts`.
2. Compare API results on `js`, `jsx`, `ts` and `vue`, with `cognitive`
   loaded and without it. Without it, nothing differs. With it, explain each
   difference by an optional self-call, and check each against the source.
3. Run 12 fresh launches each of `api` and `api --extension cognitive` on
   `js` and on `ts`, in rotation, with a new `--out` each under
   `.planning/evidence/pr-774/`. Baseline: a detached worktree of the master
   commit the story branch started from.
4. Combine each comparison with `combine_launches.py`.

Proof: the comparison shows no unexplained difference, and four combined
reports exist. If all four say `passes`, skip slice 5 unless the review
found a defect. If one says `confirmed-slowdown`, slice 5 runs. If one says
`inconclusive`, its gate stays pending under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md):
decide a quieter rerun of that whole comparison before it starts.

Condition: a quiet host on AC power, for 48 launches of a minute or more.
Check `uptime`, `pmset -g batt` and other Lizard sessions, because sibling
stories use this host for timing. On December 24 the load average was 4 to
10 with other sessions running. On a busy host, defer the timing and keep
the comparison of results.

Result, for `738c25c4` against `2baabd4f`:

- API results of 861 files (`js`, `jsx`, `ts` and `vue`; 1471 functions), with
  `cognitive` and without it: no difference. The corpora hold no bare
  `name?.()`, so this shows only that other code keeps its results. A control
  file with `return run?.(n)` differs by one cognitive point and nothing else.
- Twelve launches of each comparison, one at a time, each started at a load
  below 5:

  | Workload | Change | 95% interval | Verdict |
  | --- | ---: | ---: | --- |
  | `js` | +0.82% | -0.35% to +2.01% | `passes` |
  | `js`, `cognitive` | +2.25% | +0.45% to +4.08% | `confirmed-slowdown` |
  | `ts` | -0.57% | -1.71% to +0.58% | `passes` |
  | `ts`, `cognitive` | +0.70% | +0.07% to +1.33% | `passes` |

- Three first launches overlapped test suites of another session. They were set
  aside before the later launches ended and replaced at the end.
- One launch of `js` with `cognitive` gave +10.14% while the load rose from
  3.4 to 6.2. It stays in the result, because the load at the end of a launch
  was looked at only after its value was known. The other eleven average +1.6%,
  so slice 5 runs either way.

### 5. Correct what the review or the measurement found

Type: Behavior

Status: done

Applies only when the review before slice 3 found a defect, slice 4 found an
unexplained difference, or slice 4 confirmed a slowdown.

Behavior: Given the story branch, the reviewed defect has a test that failed
before its correction and passes after it, the comparison of slice 4 has no
unexplained difference, and each slowed comparison measured again with 12
fresh launches has an upper bound below 3%.

Slice 4 confirmed a slowdown of `js` with `cognitive`, and it has one owner.
`cProfile` shows 0.5% more calls and no function with more own time. The cost
is in garbage collection: the counter makes a `WeakSet` for every file, and
each one leaves reference cycles. Thirteen passes over `corpus/js` run 805 young
collections on master and 856 on the branch, which frees 50,000 more objects.
With plain sets they run 812. A context lives for one file, so a plain set
keeps a discarded function no longer than that. Use plain sets in
`cognitive_counter.py` and in `recursive_var_scope`.

Another session lands 22 pull requests before this story, and six of them
change the same reader. So measure what will land, and measure it whole:
merge master with those pull requests into the story branch, take that master
as the baseline, and run 12 fresh launches of all four workloads in rotation.
Decided on December 25 before the first of these launches: a launch starts at
a load below 5 with no other benchmark running, and is replaced only if
another session reports or records its own test suite or benchmark during it.
No launch is added or replaced for its result or for its load at the end.

If the findings are more than one defect or one slowed
owner, stop and refine this slice first.

Proof: the tests of slice 3 pass, the result comparison of slice 4 is
repeated without a new difference, and `combine_launches.py` reports
`passes` for each comparison that had missed. The same host condition
applies.

Result: plain sets are in `8f75a4cb`. Master at `9898146b`, with the 19 pull
requests, is merged into the story branch. It conflicted in one file,
`typescript_preprocess.py`, and brought it to 258 lines, so the lookahead after
`async ?` moved to `read_async_question` in `typescript_signatures.py`.
API results of the 861 files equal those of that master. Twelve launches of
each workload on December 25, all kept, against that master's product code:

| Workload | Change | 95% interval | Verdict |
| --- | ---: | ---: | --- |
| `js` | -0.02% | -1.24% to +1.22% | `passes` |
| `js`, `cognitive` | +1.20% | +0.23% to +2.19% | `passes` |
| `ts` | -0.22% | -1.02% to +0.58% | `passes` |
| `ts`, `cognitive` | +0.24% | -0.78% to +1.27% | `passes` |

The merged tree has the code that was measured; one comment moved up a line
afterwards. On it the full suite gives 5679 passed and 6 skipped, on Python
3.9 and 3.8, and `make` passes.

## Review of the PR head

Done December 24 before slice 3, on the diff of `b7af4392` against its merge
base `dcb52b0c`. No defect was found, so the review gives slice 5 no work.

- 122 forms of declarations, patterns, loops, `catch`, `switch`, parameters
  and type annotations were scored in `.js`, `.jsx`, `.ts` and `.tsx`, each
  against the same source with a call to another name. No form gets a wrong
  point. Two miss it: G1 below, and TypeScript's `run!?.(n)`, where the bare
  `run!(n)` gets none either. 21 more forms compared with the bare call
  added G2.
- The rewritten `JavaScriptBindings.read_token` returns the same events as
  master's. Its early return covers exactly the tokens that master sent to
  the expression branches.
- 38 uses of `using` as a plain name, a declaration or a loop binding give the same
  functions, CCN, tokens and lines with `cognitive` and without it. One
  differs: with `cognitive`, the arrow in `using x: T = () => 1` is named
  `x`, as it is after `const`. Without it the name stays `T`, as on master.

## Story obligations

### G1. A braceless loop body hides the name until its enclosing block ends
Reported: slice 3 — "for (const run of n) run(); return run?.(n) gets no point"
Story clause: "only when the call reaches the function itself"
Disposition: no user cost "Today no optional call gets that point": the function keeps the score that it has today, and no wrong point is added. The PR states this limit in a comment, because no token ends such a body. The loop variable must carry the function's own name.

### G2. An optional call in a parameter default gets no point
Reported: slice 3 — "function run(n = run?.(1)) gets no point"
Story clause: "only when the call reaches the function itself"
Disposition: no user cost "Today no optional call gets that point": the function keeps the score that it has today. The plan's slice promises calls in the function's body.

## Verification and PR disposition

Run each slice's focused proof at its boundary. Before completion run the
[repository checks](../../../AGENTS.md) `nix develop -c python -m pytest`
and `nix develop -c make`. Serialize every Nix entry in one checkout.

After master has the merge and its hosted checks pass, confirm the five
examples through the CLI on updated master, and confirm that #774 shows as
merged. If GitHub left it open, close it with a comment that names the merge
commit, when that action is authorized. Acknowledge any correction from
slice 5 on the PR, when authorized. Delete `.planning/evidence/pr-774/` at
wrap-up.

## Proof map

| Promise | Slice | Proof |
| --- | --- | --- |
| `name?.()` that reaches the function adds a recursion point | 3 | The 12 tests that fail on master, and examples 1 and 2 |
| A parameter or local binding of the name adds none | 3 | The PR's other tests, and examples 3 to 5 |
| The head's changes after `dbcb0430` are reviewed | Before 3, 5 | The review's findings, each with its test |
| Other sources and runs without `cognitive` keep their results | 4 | The result comparison on four corpora |
| Each of the four workloads has an upper bound below 3% | 4, 5 | Four combined launch reports |
| #774 is merged or replaced | Verification | The PR's final state and the examples on master |

## Plan review

Slice-plan refinement was not needed: five slices, each with one proof loop.
Slices 1 and 2 are two Structure slices before one Behavior, split only to
keep each within its time. Two concerns remain and both are bounded. The
conflicts of slice 3 are known against `0bc0ea1e`; the slice repeats the
check and names its stop. Whether slice 5 runs, and how
large it is, depends on the review and on slice 4; slice 5 names the stop
for a larger correction.

## Execution complete

Product advice: no change. The four forms that the story leaves out stay out,
because no report asks for them.
