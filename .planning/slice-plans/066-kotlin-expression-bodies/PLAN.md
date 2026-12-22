# End Kotlin expression bodies before the next statement

**Identity:** SEED-091#pr-770-kotlin-expression-bodies

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-770-kotlin-expression-bodies)
and [PR #770](https://github.com/terryyin/lizard/pull/770) at
`7e84e582790f2da0b058dd438c5346c9feb7bbcd`.

## Goal and scope

Kotlin users should see each function's complete expression and only its
own decisions. Preserve nested functions, parameters and accessor boundaries.
Keep all contributed tests and add the missing observations below. Leave
other languages, general type parsing and metric definitions unchanged.

## Current decisions

- Adapt the contributor's revised solution on current master and credit the
  contributor. The December review of `f0d65df4` predates the rewrite.
  Recheck the head before resolving #770. Record the verified replacement
  or merge and only close a superseded PR after landing with authority to do so.
- Follow `ScalaReader.preprocess` and `ScalaStates.end_body_before_line`.
  Kotlin's reader offers the next significant token to the innermost open
  expression before `line_counter`, `token_counter` and `condition_counter`
  charge it. The body decides whether it continues. Scala's tokens and
  its rule for a following brace differ. Keep the Kotlin rules local.
- Reuse `SwiftReplaceLabel.preprocess` for labels and member names, the
  Kotlin declaration and brace states for nested functions and the existing
  implied-semicolon hook for nesting metrics. No private Swift access,
  duplicate global keyword list or per-token `__call__` override. Inspect
  ahead only at an ambiguous prefix or callback comma.
- Follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  for function and metric names. Use the [file size check](../../../.agents/skills/dough-post-change-refactor/references/refactor-checks.md#file-size)
  on changed modules. Group contributed tests by behavior in focused Kotlin
  modules so neither the 271-line general file nor a 641-line test file
  needs to grow.

## Decisive premises

Observed under Nix Python 3.9 in a temporary archive of this preparation's
`1d2979c5`. Applied the test diff from `git diff 1d2979c5...7e84e582 -- test/`
first, then the corresponding reader diff over the current parameter code.
Removed the archive after each trial. These observations establish the
integration path. Execution must verify the reorganized change.

| Consumer and input | Observed result |
| --- | --- |
| `analyze_file.analyze_source_code("a.kt", source)` on the PR description's complete Call example | Before and after, respectively, receive ended at 3 and 2, tryReceive at 12 and 10. Corrected NLOC and token counts were (1, 15) and (5, 28). Parameters remained input and type. Both accessors stayed separate. |
| Same API on the seed's four-line outer block and on a four-line when followed by val | score took the if and ended on line 4 with CCN 2. The patch gave score 2–2 and outer 1–4 with CCN 1 and 2. The when ended at 4 instead of 5 with CCN 2. |
| `python -m pytest -q --tb=no test/test_languages/*[Kk]otlin*.py` | 42 failed and 109 passed with just the tests. All 151 passed with the patch, also after removing its duplicate global dispatch filter. With only TYPE_KEYWORD disabled in Kotlin, all 25 tests in the augmented testKotlin.py passed, including the previously failing type case. |
| `python -m pytest -q --tb=short test/test_languages test/test_extensions` with the patch | 4,151 passed and 4 skipped. The revised reader fits current parameters but leaves kotlin_states.py at 530 lines. |
| Same Kotlin suite without the callback type check and nesting notification | Only the consecutive nesting test failed. The two emptyMap tests still passed. Direct API observations in slice 5 expose the lost tokens. |
| Same trial also bypassing annotations and labels | Six more failures, all for annotated continuations or labelled lambdas. The other 144 passed. |
| `FileAnalyzer(get_extensions(["ns", "nd", "cognitive"]))` on three successive one-line if/else functions | Maximum nested structures rose from 1 to 3 to 5 on master. Each was 1 with the patch, at nesting depth 1. The local score example moved cognitive complexity 1 from score to outer. |

## Ordered slices

### 1. Separate Kotlin declaration parsing from body dispatch

Type: Structure

Status: done

Structure: Isolate the parameter collector and signature states, including
receiver and type tracking, from the 337-line kotlin_states.py. Keep
KotlinStates as the reader's entry and preserve dispatch through GoLikeStates.
This exposes the inherited keyword handling corrected in slice 2 and keeps
formal parameter commas independent of expression boundaries.

Proof: Run the focused suite below before and after. Compare names, long
names, parameters, ranges, token counts and CCN on the same Kotlin inputs,
including defaults, receivers, annotations and accessors. Preserve the
existing type failure in a scratch check until slice 2.

Accepted proof: `FunctionSignature(GoLikeStates)` in
`lizard_languages/kotlin_function_signature.py` reads formal parameters,
the receiver and an open type. `KotlinStates` subclasses it and still
ends expression bodies. Focused Kotlin pytest, including
`testKotlinComma.py`, passed 106 tests after the split
(`after-signature-init.log.run.json`, exit 0). Direct `analyze_file`
names, long names, parameters, ranges, NLOC, token counts and CCN
matched the pre-split run except a Nix dirty-tree warning. The
`type-keyword-scratch` source still reports no functions.

Learning: later expression-body slices edit `kotlin_states.py`. Signature
and parameter-comma work edits `kotlin_function_signature.py`. Slice 2
still disables the inherited `type` keyword.

### 2. Preserve block boundaries after a name spelled type

Type: Behavior

Status: done

Behavior: When a Kotlin block ends after job.type or a use of the parameter
type, disable the inherited Go type-declaration transition in Kotlin so
the closing brace returns to the caller.

Proof: Port the PR's type identifier test. Require label 3–5, normalize
7–10 and fallback 12–14, with CCN 1, 2 and 1. Confirm the failure first.
Keep Go coverage green.

Accepted proof: `KotlinStates.TYPE_KEYWORD` is `None`.
`GoLikeStates.TYPE_KEYWORD` stays `'type'`. Before the assignment the
ported test failed with `[]` (`before-type-identifier.log.run.json`,
exit 1). After it, `testKotlinTypeIdentifier.py` reports label 3–5 CCN 1,
normalize 7–10 CCN 2 and fallback 12–14 CCN 1. Kotlin and Go focused
pytest passed 79 tests (`after-type-module.log.run.json`, exit 0).
The test lives in its own module so `testKotlin.py` stays 271 lines.

### 3. End the innermost expression before the next token is counted

Type: Behavior

Status: done

Behavior: Adapt the revised PR's reader loop and expression state as one
change. Replace the old expression enders. Share open bodies across clones,
local classes and when branches. Resume the parent on an outside delimiter,
a new statement or EOF. Delegate nested declarations to the usual states.
Keep the continuation decision with the body state, separate from
signature parsing. Initially a prefix can interrupt a continuation
(slice 4), an inner type comma can end a callback early (slice 5), and
nesting can carry over between functions (slice 6). Keep these cases in
the scratch suite until their owning slices.

Proof: Port the expression tests for ranges, continuations, nested functions
and ordinary delimiters. Run the focused suite and add these direct checks.

- Use the full Call fixture and assert the seed's four ranges, CCN,
  parameters, NLOC and token counts above. Check the local score example
  with the cognitive extension. Compare nested object and anonymous
  functions in block and expression forms in the contributed await test.
- Follow the existing when fixture with a property. End at the closing
  brace with CCN 2. Preserve the PR's try/catch/finally, if/else, dot,
  Elvis, logical, cast and infix spans, including flags 2–5 and upTo 6–7.
- Keep a plain trailing lambda after a call and leave a separate lambda
  after a cast outside. Keep the enclosing else, comma, semicolon and
  unmatched bracket outside the callback. Check EOF without a final newline.

Use this Call fixture from the PR description, beginning on line 1.

```kotlin
class Call {
    fun receive(input: CharSequence): String = input.toString()
    var limit: Int = 0
}

fun Call.tryReceive(type: CharSequence): String? = try {
    receive(type)
} catch (_: IllegalArgumentException) {
    null
}

var Call.visibleLimit: Int
    get() { return limit }
    set(value) { limit = value }
```

Accepted: `KotlinReader.preprocess` offers each significant token to the
innermost open `KotlinExpressionBody` before the counters charge it.
The Call fixture reports receive 2–2 CCN 1 NLOC 1 tokens 15, tryReceive
6–10 CCN 2 NLOC 5 tokens 28, and get/set on lines 13 and 14. The score
example keeps cognitive 0 on score and 1 on outer. Focused Kotlin pytest
passed 137 tests after the reader change and again after refactor. Language
and extension suites passed 4152 tests and skipped 4. PR #770 stays open
at `7e84e582`.

### 4. Follow annotated expressions and labelled trailing lambdas

Type: Behavior

Status: done

Behavior: When a prefix can introduce either a continuation or the next
declaration, inspect the token following the annotation or label. Keep
the body open for the operand or a call's trailing lambda.

Proof: Port the annotation and label tests and run the focused suite.
Check accumulate 1–4 with CCN 2 and count 6–6 before the annotation on
countLegacy 9–11. Cover grouped annotations before add@, multiline
arguments, an annotation on the equals line and a completed annotated cast.

Accepted: the continuation already inspects after `@` and after a label.
Named ranges match: accumulate 1–4 CCN 2, count 6–6, countLegacy 9–11,
grouped `add@` total 1–6 CCN 2, multiline `f` 2–4, equals-line `unchecked`
2–3, annotated cast `natural` 2–2. The seven contributed tests live in
`testKotlinExpressionAnnotations.py`. Focused Kotlin pytest passed 144
tests after the port and again after the coordinator recheck. The reader
was unchanged, so the language and extension suites were not rerun.

### 5. Keep complete generic calls inside callbacks

Type: Behavior

Status: done

Behavior: A callback owns both type arguments of emptyMap. Its caller owns
the next argument, also when the callback ends with a comparison. Adapt the
PR's selective check at the ambiguous comma, reusing slice 4's annotation
handling. A name's capitalization cannot decide whether it is a type.

Proof: Port the callback type and comparison tests. In both handlers
fixtures check the anonymous function's 16 tokens and the caller's 21,
with CCN 1 and 2. Splitting after the inner comma in
`emptyMap<String, (Int) -> Int>()` gives ranges 2–3 and 1–5. In the scratch
trial bypassing the check gave 7 or 11 callback tokens and ended the split
case at 2. Require that discrimination and keep the negative controls
for LIMIT followed by a call, index or conditional. Check that the
conditional remains in classify. Run the focused suite.

Accepted: the reader already kept complete generic calls inside callbacks
on HEAD `04b0998a`. Named observations match: both handlers fixtures give
anonymous 2–2 CCN 1 tokens 16 and handlers 1–4 CCN 2 tokens 21; the split
after the inner comma gives 2–3 and 1–5; classify stays CCN 2; LIMIT
followed by a call or index keeps the next argument in the caller.
Bypassing `_in_type_arguments` gave callback tokens 7 or 11 and ended the
split case at 2. The six tests live in
`testKotlinExpressionCallbacks.py`. Focused Kotlin pytest passed 150
tests after the port and again after the coordinator recheck. The reader
was unchanged, so the language and extension suites were not rerun.

### 6. Reset nesting at a real statement boundary

Type: Behavior

Status: done

Behavior: Pass the body's statement-end decision to ns and nd through
implied_semicolons. Closing a callback inside an index must leave its
enclosing statement open.

Proof: Port the three nesting tests. Compare three consecutive expression
functions with their braced equivalents. For both bracket placements the
anonymous function contributes (0, 0) and the outer measurements equal
the indexed-value control. Rerun the complete PR set, including cognitive
complexity, and the repository checks below.

Accepted: consecutive expression and block functions each report nested
structures and nesting depth (1, 1). Index callback anonymous (0, 0) and
`f` (3, 2) match the indexed-value control. Next-line bracket callback
anonymous (0, 0) and `select` (4, 2) match that control. Consecutive
expression functions with cognitive complexity each report (1, 1, 2).
The score example keeps cognitive 0 on `score` and 1 on `outer`. The three
tests live in `testKotlinExpressionNesting.py`. Focused Kotlin pytest
passed 153 tests after the coordinator recheck of the refactored reader.
Language and extension suites passed 4168 tests with 4 skipped.

### 7. Keep the remaining contributed expression tests

Type: Behavior

Status: done

Behavior: Restore the two contributed tests omitted when the PR suite was
split into focused modules. A parenthesized cast must leave the following
lambda outside `snapshot`. An anonymous comparison to a number must end at
the comma so the next argument stays with `f`.

Proof: Port `test_cast_to_parenthesized_type_does_not_take_next_lambda`
and `test_anonymous_function_body_with_a_comparison_ends_at_a_comma` from
PR #770 at `7e84e582`. Keep the existing LIMIT comparison controls. Run
the focused Kotlin suite.

Accepted: the two contributed tests are restored. The parenthesized cast
reports snapshot 3–3 CCN 1 and handler 1–5 CCN 2. The comparison-comma
fixture reports anonymous 3–3 CCN 1 and `f` 2–5 CCN 2. LIMIT controls
remain. The tests live in `testKotlinExpressionContinuation.py` and
`testKotlinExpressionCallbacks.py`. Focused Kotlin pytest passed 155
tests. The reader was unchanged, so the language and extension suites
were not rerun. The refactor pass found the restored tests already clean.

## Verification

Use Kotlin source strings through get_kotlin_function_list or analyze_file
and real FileAnalyzer extensions where named. Run
`nix develop -c python -m pytest -q test/test_languages/*[Kk]otlin*.py`
per slice and the language and extension suites after the reader changes.
Check the contributed test inventory against the pinned diff. Review
module sizes and the single continuation path, refactor and commit with
each slice. Before completion run `nix develop -c python -m pytest` and
`nix develop -c make` per [AGENTS.md](../../../AGENTS.md).

## Learnings

- Continuation lives in `KotlinExpressionBody`. The reader offers each
  significant token; the body decides whether it ends. Signature parsing
  stays in `kotlin_function_signature.py`.
- Adapting the revised PR continuation made the slice 4 annotation and
  label observations pass before their tests were ported. Slice 4's
  product work was those seven tests in
  `testKotlinExpressionAnnotations.py`. Slice 5 emptyMap callback cases
  already passed; the product work was the six tests in
  `testKotlinExpressionCallbacks.py`. Slice 6 notifies ns and nd through
  `implied_semicolons` when an expression body ends at a new statement.
  A bracket or comma still ends the callback and leaves the enclosing
  statement open. The body records that statement-end decision on the
  original closing token, because annotation lookahead can replace the
  local token.
- Setter parameter names on the Call fixture remain empty, as on the
  pre-slice reader. The seed asked that accessors stay separate on lines
  13 and 14.
- Completion inventory against PR #770 at `7e84e582` found two contributed
  tests missing after the focused-module split:
  `test_cast_to_parenthesized_type_does_not_take_next_lambda` and
  `test_anonymous_function_body_with_a_comparison_ends_at_a_comma`.
  Direct observation on `8044d922` already matches the PR assertions:
  snapshot 3–3 CCN 1 with handler 1–5 CCN 2, and anonymous 2–2 CCN 1
  with `f` 1–4 CCN 2. Slice 7 restores those tests.

## Execution complete

Product advice: no change. Keep current queue order. Remaining parser work,
including SEED-094’s Kotlin nesting qualification, stays where it is.

## Plan review

Slice-plan refinement was unnecessary. The six slices reuse the tested
PR changes in bounded steps, each with one proof loop. One continuation
decision serves the counters and nesting extensions. Review found no
remaining slice-specific concerns.
