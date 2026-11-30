# Close nested true arms in brace-language cognitive complexity

**Identity:** SEED-082#nested-ternary-cognitive-brace-languages

**Source:** [Nested ternary false-arm cognitive nesting](../../seeds/SEED-082-deferred-pr-corrections.md#nested-ternary-cognitive-brace-languages), found in the review of PR #795 and reproduced at `13011f5c`.

## Goal and scope

Report cognitive complexity 5 when a brace-language ternary has one ternary
inside each arm. Apply the same depth rule in expression-bearing control
headers. Preserve nested false-arm chains, bracket and brace boundaries,
existing ternary recognition, and other metrics. Changes to language syntax,
tokenization, and unrelated scoring are outside this correction.

## Current decisions

- Reuse `_BraceCounter._conditional_alternate` in
  [`cognitive_brace.py`](../../../lizard_ext/cognitive_brace.py). It already
  finds the nearest open true arm at the current brace and bracket depths
  and discards completed ternaries above it. Keep this call before control
  header routing in `_process`. The existing `_Frame` and ternary lookahead
  already carry the nesting and operator recognition state.
- Let profiles with reader-tagged colons, currently the JavaScript family,
  continue to rely on those tags. The existing reader distinguishes
  conditional separators from other colons and uses the arrow-ending tag
  for function ownership. Let other brace profiles pass ordinary colons
  through the same frame transition and disregard an ordinary colon after
  `?` to preserve GNU C's omitted-middle operator. Keep the selection in
  [`cognitive_profile.py`](../../../lizard_ext/cognitive_profile.py) and
  the brace counter. The expression-arm transition belongs to the extension.
- Use function, language reader, and extension as defined in
  [ADR 0001 — Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  The PHP example groups the nested false arm to follow
  [PHP's ternary associativity rules](https://wiki.php.net/rfc/ternary_associativity).

## Decisive premises

Observed at `13011f5c` in the preparation worktree. The temporary cases used
`FileAnalyzer(get_extensions([Cognitive()])).analyze_source_code` through
`analyze(filename, source)` from `testCognitiveComplexity.py`, with real
source, function identity and cognitive score assertions, and no substitutes.

| Consuming operation | Observation |
| --- | --- |
| Analyze the seed's examples using the language readers selected by `.c`, `.cpp`, `.java`, `.cs`, `.php`, `.swift`, `.js`, and `.ts`. | `nix develop -c python -m pytest -q test/test_extensions/testCognitiveTernaryArms.py` gave 8 failures and 4 passes on the product baseline. The dual-arm cases failed in the six readers without tagged colons, as did C's control header and GNU omitted-middle example. The JS and TS dual-arm cases scored 5, the C false-arm chain scored 6, and the C# named-argument example scored 5. |
| Analyze the same sources with ordinary colons routed to the existing transition and JavaScript-family tags retained. | The same command with the scratch counter/profile changes gave 12 passes. Removing only the omitted-middle guard left 11 passes and made the GNU example report 6 instead of 5. |
| Run the current analyzer, extension, and reader consumers with the scratch change. | `nix develop -c python -m pytest -q` gave 4,216 passes and 6 skips, including the 12 scratch assertions. The existing peer comma, grouped ternary, header, and JavaScript conditional-colon cases passed. `nix develop -c make` completed, including the style check. All 12 cases returned identical function names, CCN, NLOC, and token counts before and after. The scratch counter and profile were 249 and 171 lines. All scratch edits were reverted. |

## Ordered slices

### 1. Keep both arms at the same nesting level

Type: Behavior

Status: done

Behavior: When a ternary's true arm contains a completed conditional and
its false arm starts another, score both nested conditionals at one level
under the outer one. Use the same transition inside a control header and
keep the outer nesting in a chain of false arms.

| Promise owned by this slice | Observable proof |
| --- | --- |
| Correct scores through the shared brace counter. | Add the seed's parameterized dual-arm cases and the C header case in `test/test_extensions/testCognitiveTernaryArms.py`. Use the existing `analyze` helper with a filename and real source. Assert the returned function's identity and CogC. Expect the newly corrected cases to fail on the baseline. |
| Existing branch and expression boundaries. | In the same test module, cover C's false-arm chain and GNU omitted-middle operator and the C# named argument. Run the existing grouped-ternary, peer-comma, control-header, and JS/TS arrow and annotation tests. |
| Other metrics and function results. | On the changed examples, compare function names, CCN, NLOC, and token counts before and after the change. Run the full pytest suite required by [AGENTS.md](../../../AGENTS.md) because this counter is shared. |

Proof: Run `nix develop -c python -m pytest -q test/test_extensions/testCognitiveTernaryArms.py test/test_extensions/testCognitiveComplexity.py test/test_extensions/testCognitiveControlHeaders.py test/test_extensions/testCognitivePeerCommaEndsTernary.py test/testJavaScriptImpliedSemicolons.py`, then `nix develop -c python -m pytest` and `nix develop -c make`.

## Accepted proof

Slice 1 at `7428345e` plus the change. The new
`test_ternary_arms_cognitive_complexity` cases in
`test/test_extensions/testCognitiveTernaryArms.py` gave 8 failures and 4
passes on the baseline, then 12 passes. The focused proof command gave
219 passes, `nix develop -c python -m pytest` gave 4,264 passes and 6
skips, and `nix develop -c make` exited 0. For all 12 sources, function
names, CCN, NLOC, and token counts were identical before and after.
Replacing the `state.prev != '?'` guard failed only the GNU omitted-middle
case. The refactor pass made no edits. The counter and profile are 249 and
171 lines.

## Plan review

Slice-plan refinement was unnecessary because one bounded change owns the
branch transition and its proof. The scratch result fits in the two
existing extension modules and leaves the reader paths intact. The review
found no remaining slice-specific concerns.

## Execution complete

Product advice: no change. The correction aligns brace-language ternary
scoring with the JavaScript family, matching the maintenance direction.
Kotlin elvis, a C# nullable cast, C++ `case` and range-`for`, an
Objective-C message, and a Swift dictionary literal scored the same before
and after the change.
