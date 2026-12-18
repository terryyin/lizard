# Keep TypeScript call type arguments inside their expression

**Identity:** SEED-091#pr-800-ts-call-type-arguments

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments)
and [PR #800](https://github.com/terryyin/lizard/pull/800) at `9aaffa7a`.

## Goal and scope

A TypeScript user should get the same cognitive complexity for a generic
call and its inferred form. A following keyword-named method must retain
its own CCN. Correct the field boundary first, then distinguish commas in
TS and TSX call types from expression separators. Preserve JS comparisons
and arrow signatures. Leave broader type grammar and other statement
boundaries alone.

## Current decisions

- Base the correction on current master. Reuse the contributor's examples
  and credit the contribution. The PR predates the current type argument
  reader. Porting its independent grammar would put two readers in charge
  of the same brackets.
- The language reader decides what a comma separates. Use one marked comma,
  like the existing optional question mark, with its spelling and token count
  intact. The property reader and cognitive extension consume that decision.
  Method recognition depends on the preceding field ending, never on a comma
  having reset the property state.
- Follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  for reader, function and metric names. Keep the public reader imports and
  hooks stable. Apply the [250-line check](../../../.agents/skills/dough-post-change-refactor/references/refactor-checks.md#file-size)
  at the seams below. Sizes are lines at the observed revision.

## Decisive premises

Observed in the preparation worktree at `8efad01a` under Nix Python 3.9.
Temporary trials used a clean archive of that revision here and were removed.
They tested the behavior, leaving the module moves and final timing for execution.

| Consumer and input | Observed result |
| --- | --- |
| `analyze_file.analyze_source_code` on the seed class in TS and TSX | No functions after `1` or `fn()`. After `1;` or the generic Map initializer, one `catch` on line 2 with CCN 2. The same missing method follows `1` in JS. |
| Trace of the same call for `n = 1` | At `member_name_context`, the active class still holds the value and last token `1`. The newline flag is false until dispatch of `catch`. Checking `_ends_field_value()` there failed. Using expression completion at name classification recovered the method and left `obj.\n catch(e)` a call. |
| `cogc` on the seed returns in TS and TSX | Generic 2, inferred 3, comparison array 2. The combined trial gave 3, 3, 2 and kept both field examples at CCN 2. |
| `TypeArguments` on tokens following `<` | Nested `ReadonlyArray<number>` closed correctly. Both `this.min` and `typeof this.min` lost the simple-reference classification at the dot. The trial treated the query operand as a qualified reference only in call lookahead. |
| `python -m pytest -q` on `9aaffa7a:test/test_extensions/testCognitivePeerCommaEndsTernary.py` copied beside the current tests | 21 failed and 14 passed before changes. Using outer ternary depth still failed seven default cases. Following the initializer reader for arrow disambiguation passed all 35. With the copied module, `test/test_languages` and `test/test_extensions/testCognitive*.py` the final trial gave 3,993 passed and 4 skipped. |
| Installed paired benchmark's `Worker` (`python -I`, one loop and stability check per profile below) | All three analyzed 121 inputs and returned stable observations. The worker digest omits cognitive scores, so the metric assertions below are essential. This checks the measurement route only. |

## Ordered slices

### 1. Separate class field boundaries from object construction

Type: Structure

Status: done

Structure: In `javascript_objects.py` (353), group member context,
field endings, modifiers and class `new` handling in a class-member mixin.
Keep object entry, computed names and object dispatch together. Compose
through `JavaScriptObjectsMixin` so `TypeScriptStates` and the reader keep
the same methods. This gives slice 2 one place to decide field completion.

Proof: Before moving code, pin the working semicolon and Map examples
through `analyze_file` in `testJavaScriptClassFields.py`. Run the focused
suites below before and after the move. Compare names, ranges, parameters,
CCN and token counts on the frozen inputs.

Accepted: `Test_keyword_method_after_a_completed_class_field` in
`test/test_languages/testJavaScriptClassFields.py` observes one `catch`
on line 2 with parameter `e`, CCN 2 and 11 tokens for the semicolon field
in JavaScript, TypeScript and TSX, and for `new Map<string, number>()` in
TypeScript and TSX. The focused language and cognitive suites passed
before and after the move (3961 passed, 4 skipped). Run records:
`slice1-before.log.run.json` and `slice1-after.log.run.json`.

### 2. Recognize a method after a semicolonless field

Type: Behavior

Status: done

Behavior: When a keyword with a method signature follows a completed field
on the next line, classify it as a member before counters see it. Reuse the
expression-ending rule at the active class boundary. Leave member access
and genuine control flow alone.

Proof: Extend the same tests with the failing `1` and `fn()` cases.
Assert exactly one `catch` on line 2 with CCN 2 and parameter `e` in TS
and TSX. Check the shared JS path with `1`. Compare with the semicolon
and Map controls and assert no method for `n = obj.\n catch(e)`.

Accepted: those three cases now report `catch` at line 2 with parameter
`e`, CCN 2 and 11 tokens. `n = obj.` across a newline still reports no
functions. The new cases failed before the change (`slice2-before.log.run.json`,
exit 1) and the focused language and cognitive suites passed after
(`slice2-after.log.run.json`, 3965 passed, 4 skipped).

### 3. Separate token lookahead from reader and runtime dispatch

Type: Structure

Status: done

Structure: Prepare the two readers of punctuation for slice 4.

- In `typescript.py` (520), isolate the preprocessing loop from token
  definitions and tokenizers. Keep reader dispatch, interpolation counting
  and generation on the reader. Move signature lookahead helpers out of
  the loop as needed, keeping a single iterator owner. Preserve exports
  used by JS, TSX, Vue and Svelte.
- In `typescript_states.py` (424), separate statement and expression
  dispatch from state lifecycle and block handling. Group declaration
  and marker handling separately from expression tails as needed. Keep
  `TypeScriptStates` as the recursive state class and preserve dispatch order.

Proof: Run the focused suites, including `testTypeScriptReaderDispatch.py`
for configured hooks, parameter names and parallel analysis. Compare the
same public observations as slice 1 against the preceding slice. Keep both
moves behavior preserving and check module sizes and imports.

Accepted: the focused language and cognitive suites passed before and after
the move (3965 passed, 4 skipped; `slice3-before.log.run.json` and
`slice3-after.log.run.json`). Reader dispatch, interpolation counting and
generation stay on `TypeScriptReader`. The preprocessing loop is
`TypeScriptPreprocessMixin`. `TypeScriptStates` remains the state class.
JS, TSX, Vue and Svelte still import `TypeScriptReader`, `Tokenizer` and
`JSTokenizer` from `typescript`. Every new module is under 250 lines.

### 4. Keep type argument commas inside a call

Type: Behavior

Status: planned

Behavior: At a possible TS or TSX call, use the existing `tee`, lookahead,
yield and break pattern. Resume from the buffered iterator even on a failed
match. Confirm the type list and following call before marking commas.
Use `TypeArguments` with the call-specific query distinction above.
Retain constructor handling and `arrow_type_parameter_bounds`, using the
active initializer's ternary depth for `async`. Keep ordinary tokens off
this lookahead path. Consume the mark at the property reset and in
`_BraceCounter` (`cognitive_brace.py`, 238).

Proof: Port the PR cases into `testCognitivePeerCommaEndsTernary.py` using
`cogc` and `analyze_file`. Require the baseline failures before the fix.

- Both seed call forms, nested references, `typeof this.min`, property
  conditionals and the property logical chain score 3. Comparison arrays
  score 2 in the PR controls, and `x < y ? 1 : 0` scores 1.
- Calls named `async` in expressions, properties and parameter defaults
  score 3, including member access. The nested default gives `[3, 0]`.
  The generic async arrow retains parameters `x, y`, line 2 and 14 tokens,
  and `build` spans lines 1–3 with 16 tokens.
- Rerun the field assertions with the mark active. Inspect the loop and
  trace `tee` calls on ordinary JS and TS arithmetic versus generic calls
  to exclude a wrapper on every token. Review corpus differences against
  the promised corrections. Complete the paired comparison below.

## Verification and PR disposition

For each slice run `nix develop -c python -m pytest test/test_languages test/test_extensions/testCognitive*.py`
with the glob expanded by the shell. Keep proof and cleanup with the
owning slice. Before completion run the [repository checks](../../../AGENTS.md)
`nix develop -c python -m pytest` and `nix develop -c make`.

Freeze inputs before edits. At the observed revision the four tracked JS
files under `website/frontend` plus Python AST string constants of at least
200 characters containing `function `, `class ` or `=>` in
`test/test_languages/test{JavaScript,TypeScript,TSX}*.py` gave 46 JS,
44 TS and 31 TSX files. Name each extracted input by test stem, line and
column with the corresponding extension. Add the PR and seed cases and
representative real JS/TS sources to the frozen set for final timing.
Use the same inputs on both sides.

Slice 4 owns the [paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md).
Check `uptime`, CPU count, memory pressure and competing work on the
chosen host. Defer timing during sustained competing load. Run one
comparison at a time on independent current master and candidate checkouts.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$master" --candidate "$candidate" --corpus "$corpus" \
  --workload api --out "$evidence/api.json"
```

Repeat with `--workload api-parameters` and with `--workload api --extension cognitive`,
each with its own fresh output path outside the corpus. Retain all runs
and report each 20-pair 95% interval against the runner's 3% bound.
Investigate a miss and repeat an inconclusive measurement under quieter
conditions before claiming qualification. Recheck the PR head and record
the merge or replacement disposition against the verified change. Close a
superseded PR only after its fix lands and with authority for that action.

## Execution

Story Branch mode in `/tmp/lizard-pr-800-ts-call-type-arguments` on
`cursor/typescript-call-type-arguments-279d`. Publisher
`cursor-bc-2bf8e8a2-e542-4e51-bcbc-7d638ddd279d` (Maki-chan). The claim
`ff7f16dc2b5435d2ca0109393a5b83894179768b` is on `origin/master` and on this
branch; its base is `1d2979c56d4269e0552c5b773a6cd90f14fc3f67`. GitHub Actions
workflow `python-app.yml` (Python application) observes this branch from
`/tmp/dough-ci-1000/watch-wPwiQE`. The trunk claim itself is unobserved.
Overrun replanning was not granted.

## Learnings

- Field completion for the next slice is `_ends_field_value` on
  `JavaScriptClassMembersMixin` in `lizard_languages/javascript_class_members.py`.
- `lizard_languages/javascript_objects.py` stays at 265 lines. The planned
  seam keeps object entry, computed names and object dispatch together, so
  that file was not split again.
- A keyword method after a completed field is classified in
  `member_name_context` with `ends_expression`, while the newline flag is
  still false. `_ends_field_value` still ends a field when a modifier is
  dispatched.
- Call-type punctuation for the next slice lives in
  `lizard_languages/typescript_preprocess.py`. `tee` is still only the
  existing lookahead points, not a wrapper on every token.
- Slice 3 used 15.9 active minutes and recorded one story overrun after
  the split and its proof were already complete. The promises were met,
  so the split was kept.

## Plan review

Slice-plan refinement was unnecessary. Each structural move prepares the
next behavior, and one comma classification serves both consumers. The
review found no remaining slice-specific concern.
