# Count C-family ternary arms across commas

**Identity:** SEED-088#c-family-ternary-comma

**Source:** [Selected story and examples](../../seeds/SEED-088-c-family-ternary-comma.md#c-family-ternary-comma), [PR #734](https://github.com/terryyin/lizard/pull/734), [original header limitation](https://github.com/terryyin/lizard/pull/734#issuecomment-7482343691) and [revised comparisons and parameters](https://github.com/terryyin/lizard/pull/734#issuecomment-7652543325).

## Goal and scope

Count a conditional inside a C or C++ ternary arm at its real nesting
depth. Keep peer expressions independent, including in shared headers.
Preserve public parameter names, CCN and function boundaries. Use Objective-C
messages as a shared-counter control. General statement-prefix handling and
unrelated array parameter fixes remain outside the correction.

## Decisive premises

On 2026-12-15 in this preparation workspace, compared `9bad12bf` with
scratch merges of the earlier proposal `15648a46` and the updated head
`41b0f960009fd09ce14069112f4c26008f3342bb` (tree `ce33cea8`).
The latter differs from that head only by the preparation assignment.
Used source strings and real filename suffixes through
`FileAnalyzer(get_extensions([Cognitive()])).analyze_source_code` and
`analyze_file.analyze_source_code` in the Nix Python 3.9 environment.

| Observation | Baseline | Revised proposal |
| --- | --- | --- |
| Seed's `select_value` return in `.c` and `.cpp` | 2 | 3 |
| `a ? b ? 1 : 2, c ? 3 : 4 : 5` in both | 4 | 5 |
| Peer call arguments, opposite arms, GNU `a ? b ?: 1 : c ? 2 : 3` | 2, 5, 3 | 2, 5, 3 |
| C++ comparison below, then reversed, in `.h`, `.cpp`, `.C` | 1, 2 | 3, 3 |
| C identifier and cast address controls below in `.c` and `.h` | 2, 2 | 2, 2 |
| Default digraph declaration below in `.c`, `.h`, `.cpp` | `array, count`, 27 tokens | `array, count`, 23 tokens |

```cpp
struct Cache {};
bool operator,(Cache, Cache);
using Compare = bool (*)(Cache, Cache);
int choose(bool ready, Compare compare) {
    return ready ? 1 : compare == &operator, ? 2 : 3;
}
int next(void) { return 7; }
```

With the updated tests, the earlier proposal still scored 2 in both
header orders and returned `['2', 'count']`. Its C controls passed.
On baseline production, the revised tests gave 12 failures and 372 passes
with `nix develop -c python -m pytest -q test/test_extensions/testCognitive*.py test/test_languages/testCAndCPP.py --tb=no`.
On the updated tree all 384 passed. The full scratch run
(`python -m pytest -q --tb=short` under Nix) passed 4,432 with six skips.
These comparisons establish feasibility. Recheck the actual delivery tree.

Omitting the reader changes while retaining the proposal's unmatched-colon
handling broke the digraph and qualified template controls. Reverting to
the old colon handling instead left the case body and Objective-C second
argument nested (9 and 5 instead of 8 and 4). Keep these checks together.

With the revised reader and counter but baseline `cognitive_heads.py`
and `cognitive_counter.py`, the slice checks below gave 3 failures,
3,588 passes and 4 skips. Two standalone attribute cases already failed
on baseline. The PR's `test_subscript_lambda_if_block_after_an_attribute_or_label`
passed on baseline and the full proposal but scored 5 instead of 4 in
this partial combination. Slice 2 must preserve that boundary when a
digraph becomes a bracket. All scratch copies were removed.

## Current decisions

Use the contributor's corrected transitions as the reference. Keep the
reader responsible for punctuation and declaration brackets. Reuse the
brace counter's `_Frame.conditional_alternate`, brace depth and bracket
depth for scoring. Both ordinary expressions and `_BraceHeads` already
route separators through `_pop_expression_frames`. One rule can discard
completed inner arms and stop at the first unfinished true arm. A comma
inside a C++ operator name never enters that rule.

Use [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
for metric and reader names. Follow [language support](../../../.agents/skills/lizard-language-support/SKILL.md)
for reader changes. Keep the PR's relevant cases in focused test modules
using the existing `analyze` helper and default analyzer. Leave the
1,666-line `testCognitiveComplexity.py` and 1,580-line `testCAndCPP.py`
as existing consumers. Keep the proposal's control-body handling where
needed to preserve nesting through bracket recognition.

## Ordered slices

### 1. Separate delimiter tracking from surrounding reader and counter logic

Type: Structure

Status: done

Structure: Make room for slice 2's punctuation work in
`lizard_languages/clike.py` (461 lines). Move `CppRValueRefStates` and
its `_LambdaHeader` scanner to separate cohesive modules. Keep reader
wiring, tokenization and nesting in the original module and preserve
imports for Objective-C, C#, Java, Dart and TTCN.

For the same bracket transition, separate the frame and phase definitions
from `cognitive_counter.py` (266 lines) and the expression-frame operations
from `cognitive_brace.py` (249 lines, 293 in the proposal). Preserve the
shared frame representation, imports for the brace, head, action and
indentation counters, and `_BraceCounter` for `cognitive_indent.py`.
Keep each edited file
within the [file-size check](../../../.agents/skills/dough-post-change-refactor/references/refactor-checks.md#file-size).

Proof: Run the focused command below before and after. Preserve lambda
and rvalue-reference recognition, names, ranges, CCN, cognitive complexity,
parameter lists and the baseline digraph observation.

Delivered: `CppRValueRefStates` now lives in `clike_rvalue_ref.py` (207
lines) and `_LambdaHeader` in `clike_lambda_header.py`; `clike.py` re-exports
the former. Frames and phases moved to `cognitive_frames.py` and the
expression-frame operations to the `_ExpressionFrames` mixin in
`cognitive_expression.py`, which slice 3 changes. All moves are verbatim.
The focused command gave 3,564 passes and 4 skips before and after. The
full suite on this tree gives 4,405 passes and 6 skips; the plan's 4,432
included the proposal's added tests. The digraph declaration still gives
`array, count`, 27 tokens and CCN 2 in all three suffixes. Bracket
spelling tables `_CLOSER_OF` and `_BRACKETS` remain in `cognitive_counter.py`
(245 lines), so slice 2 puts shared recognition in a new module.

### 2. Keep bracket and scope punctuation out of ternary delimiters

Type: Behavior

Status: done

Behavior: When a conditional contains `cached<:0:>` or `read<::Policy>()`,
its punctuation must survive analysis without changing arms. Share
bracket spelling recognition between the reader and the extension. Keep
it separate from `clike_states.py` (248 lines) and extract its lambda
states if needed for size. In the counter, finish a block at its own
depth even when a label or attribute precedes it inside a subscript.
Keep control-body transitions in `_BraceHeads`.

Proof: Use the PR's digraph and qualified-template examples, including
line splices, for scores 3 and 4 respectively. Replay the subscript
lambda control above for every prefix. Require `choose` on lines 1–8
with CCN 3 and score 4, then `next` on line 9 with CCN 1 and score 0.
Keep the PR's plain-bracket, label and attribute controls green when
using its body transitions. Through default analysis
of `int choose(int array<:2:>, int count) { return count > 0 && array<:0:>; }`
assert both names and count 2 in all three profiles above. Check line
range 1–1, NLOC 1 and CCN 2. With digraph tokenization expect 23 tokens
as for square brackets, since each bracket is one token. Check names
directly. Both revisions expose only `count` for ordinary `array[2]`,
so that spelling supplies a metric comparison only.

Delivered: `clike_brackets.py` holds the digraph spellings, the colon
token rule with line splices and `bracket_spelling`, used by the reader,
`_state_dec` and the brace counter. The profile flag
`track_ternary_arms` (C, C++ and Objective-C) gates the new transitions;
slices 3 and 4 read `self.profile.track_ternary_arms`. The conditional
colon is applied after the lambda scan for those languages. Label and
attribute body prefixes use `BODY_PREFIX` and `BODY_ATTRIBUTE` in
`_BraceHeads`. `testCognitiveBracketPunctuation.py` adds 43 cases; 9
failed first. The digraph and qualified-template examples already scored
3 and 4 on the slice 1 tree, so they guard the new tokenization. The
declaration now gives `array, count`, 23 tokens, CCN 2 and lines 1–1.
The full suite passed 4,448 with 6 skips after the refactor pass.
The unmatched-colon deletion in `_conditional_alternate` was not needed
here and moves to slice 3 with its case-label and Objective-C proofs.
`clike_states.py` is exactly 250 lines, so a later edit there first
extracts its lambda states.

### 3. Keep the enclosing true arm open across expression commas

Type: Behavior

Status: done

Behavior: At a comma, close only completed conditionals at that expression
depth. Respect enclosing initializer braces, matching colons and closing
delimiters. Use the same frame transitions in control headers and returns.

Proof: Assert the first three table rows. With `void record_access(void);`
on line 1 and the seed's return on line 3, check `select_value` on lines
2–4 with CCN 3 and the following `next` on line 5 with CCN 1 and cognitive
complexity 0. Check the PR's C compound literal and C++ initializer
examples (3), control header (4), case label (8) and Objective-C message
(4). Retain the peer-comma, control-header and dual-arm suites across
languages. A subsequent argument or function must start at its own depth.

Delivered: `_pop_expression_frames` keeps an unfinished true arm open at
a C-family comma and the comma pops only frames in the same brace depth.
`_conditional_alternate` now drops unmatched completed frames, needed for
the case label (8) and Objective-C message (4). The GNU label-address
`&&` hunk was needed in both `_process` and `_resolve_pending_ternary`.
`testCognitiveTernaryComma.py` covers rows 1–3, the function boundary,
initializers, control header, case label, Objective-C message and label
address; 9 failed first. The full suite passed 4,467 with 6 skips. The
refactor pass was skipped: the gated transitions reuse existing frame
state, add no representation and keep files under 250 lines.
`cognitive_brace.py` is at 231 lines, so slice 4 moves operator
handling into its own module. Its pending operator comma uses the same
`_pop_expression_frames(peer_separator=True, same_brace=...)` call.

### 4. Distinguish C++ operator names from C separators in shared headers

Type: Behavior

Status: done

Behavior: Resolve ambiguous `operator,` from the expression context before
ending an arm or dismissing a following `?`. In a shared header, the
following `?` or equality operator cannot start the next C operand.
An ordinary identifier after a separator can. Use the existing pending
token handling, with no second conditional stack.

Proof: Run the C++ example above in all three suffixes with
`compare == &operator,` and `&operator, == compare`. Check name, range,
CCN and cognitive complexity as `(choose, 4–6, 3, 3)` and
`(next, 7–7, 1, 0)`. In C and shared headers use integer parameters
`ready, operator, cached`. Require 2 for the seed's comma expression and
`(ready ? (void)0 : (void)&operator, cached ? 2 : 3)`. Retain the qualified
operator and peer-argument controls. Recheck the default parameter proof.

Delivered: `CLikeReader` owns operator-name file classification:
`cpp_operator_names` for C++ suffixes and `operator_comma_followers` for
`.h`. The developer authorized moving the header test there from the
extension during the refactor pass. The `_OperatorNames` mixin in
`cognitive_operator.py` keeps operator punctuation out of separators and
holds a header's `operator,` for one pending token. `_separate_peers`
is the one comma transition. `testCognitiveOperatorComma.py` gives
`(choose, 4–6, 3, 3)` and `(next, 7–7, 1, 0)` in `.h`, `.cpp` and `.C`
for both comparisons, 3 for the qualified operator and 2 for both C
controls in `.c` and `.h`; 7 cases failed first. The digraph parameter
proof stays green. `nix develop -c make` passed 4,484 with 6 skips and
96% coverage. Follow-up: `profile.track_ternary_arms` is checked at
about 17 sites in five `cognitive_*` modules; a C-family brace counter
variant with overridden hooks would gather them.

### 5. Keep the cognitive counter's per-token cost within the screen

Type: Structure

Status: done

Structure: Paired qualification of `bbe20fb1` against trunk `fa0bfe04`
gave cognitive API medians of 1.777 and 1.883 seconds, with a 95%
interval of [+2.79%, +11.64%]. Cognitive CLI gave 5.290 and 5.350
seconds, with [+0.72%, +9.30%]. Default API (+0.31% upper bound in its
3-second retry) and public parameters (+2.50%) passed. Profiling showed
783k more calls (+6.4%). `bracket_spelling` ran on all 188,798 non-word
tokens in `_BraceCounter._process`, about 3% of time. The new branch
checks and `_operator_punctuation` added more. The developer chose a
correction over accepting the slowdown. Reach the new per-token work only
for tokens that can need it, keeping every score, name and boundary.

Proof: Keep the full suite and `nix develop -c make` green with no test
changes. Re-measure cognitive API and cognitive CLI on the frozen
corpora in `open-dough/evidence/perf` with the same runner and options.
Both 95% upper bounds must fall below 3%. If either misses, profile the
result and return it to the developer rather than extending the slice.

Progress: `_process` now calls `bracket_spelling` only for an exact
digraph or a token of at least `SPLICED_DIGRAPH_LENGTH` characters
starting with `<` or `:`, and checks the profile flag last.
`_operator_punctuation` checks `prev == 'operator'` first. On the
affected corpus, calls from `_process` fell from 139,472 to 418. The
full suite (4,484 passed) and `make` passed with no test changes.
Round 1 used a first-character guard: cognitive API
[-1.78%, +2.84%] passed and cognitive CLI [+2.13%, +5.00%] missed. The
developer authorized one more round. Round 2, at 1-minute load 8–10:
cognitive API [-4.89%, +0.96%] passed; cognitive CLI medians 5.588 and
5.674 seconds (+1.53%) with [-5.59%, +9.19%] missed. The remaining
49k calls come from the reader's `_state_dec`. Evidence is in
`open-dough/evidence/slice5-report.md` and `perf/slice5*`. On
2026-12-15 the developer accepted the cognitive CLI residual, about
1.5% at the median on C-family input. That settles this slice without
a further reader change in `_state_dec`.

## Verification and delivery

For each slice run `nix develop -c python -m pytest test/test_extensions/testCognitive*.py test/test_languages`
with each new case collected. Observe the relevant failure before the
fix and keep passing controls. Apply independent post-change refactoring
and the full suite and formatting checks from [AGENTS.md](../../../AGENTS.md)
on the corrected revision, `nix develop -c python -m pytest` and
`nix develop -c make`.

Follow [Lizard Process PR](../../../.agents/skills/lizard-process-pr/SKILL.md)
for contributor history, review and guarded hosted disposition. Refresh
the exact head and base before relying on the proposal. Qualify the final
candidate against current trunk using the paired runner on frozen affected
sources and a broad CLI corpus. Measure cognitive API and CLI, default
API and public parameters serially after checking host load. Recheck
changed inputs and required hosted checks before any authorized merge.
The proposal's additional statement changes and reported timings give
no clearance to merge the whole PR.

## Plan review

Slice-plan refinement split the original slice into four. Reader
reorganization protects shared consumers before tokenization changes.
Delimiter safety, arm lifetime and operator disambiguation have distinct
failure signals and share one nesting rule. Each fits the 15 active
minutes with the observed proposal and focused tests. No remaining
slice-specific concern was identified.

## Execution complete

Product advice: Keep the delivered C-family behavior. Consider two
follow-ups during wrap-up:

- Java and C# still nest a lambda body's second braceless `if` when the
  lambda is a call argument. A lambda returning through two `if`
  statements scores 5 there, where C++ now scores 4. Baseline `fa0bfe04`
  also gave 5, so this is a gap, not a regression. Applying the
  bracket-depth statement rule to all brace languages would close it and
  remove several `track_ternary_arms` checks.
- `profile.track_ternary_arms` is checked at about 17 sites in five
  `cognitive_*` modules. A C-family brace counter variant could gather
  them.

PR #734 remains open. Its hosted disposition and acknowledgement need
merge and comment authority under Lizard Process PR. Performance on
`fa0bfe04` versus the delivered candidate: default API and public
parameters pass the 3% screen, and so does cognitive API in its final round. The
developer accepted the cognitive CLI residual of about 1.5% at the
median. The process finding is recorded as DD-502 in `DearDough.md`.
