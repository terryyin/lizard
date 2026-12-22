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

The overrun slice "Keep type argument commas inside a call" is omitted.
It used 18.6 active minutes, wrote an unproved mark and two consumers,
and never changed the preprocess loop. Slices 5–7 split from it and
start at zero with `--split-from 4`.

### 5. Mark commas inside a confirmed call type list

Type: Behavior

Status: done

Behavior: When preprocessing sees `<` that may open call type arguments,
`tee` once, confirm the type list and a following `(`, then resume the
buffered iterator. A failed match marks nothing. Each comma inside a
confirmed list is a `str` subclass that still spells `,` and sets
`is_type_argument_comma`. Ordinary tokens stay on the existing fast path.
Property reset and `_BraceCounter` ignore a marked comma the same way
they ignore an optional `?`. This slice does not port `typeof`, calls
named `async`, or the generic arrow.

Proof: Add only these cases to `testCognitivePeerCommaEndsTernary.py`
and show them failing before the fix. `primary ? make<string, number>(a)
: fallback ? 1 : 2` scores 3, the same as `make(a)`.
`[p ? 1 : score < low + 1, high > (score) ? 2 : 3]` scores 2.
`x < y ? 1 : 0` scores 1. Rerun `testJavaScriptClassFields.py`. Trace
`tee` on one ordinary arithmetic function and one generic call and record
that ordinary tokens are not each wrapped.

Accepted: before the fix the generic call scored `[2]` (`slice5-before`,
exit 1). After it, that call and the plain call score `[3]`, the comparison
array scores `[2]`, and `x < y ? 1 : 0` scores `[1]`. The peer-comma and
class-field tests passed together (`slice5-after`, exit 0, 22 passed).
`tee` counts were 0 on `a + b` (11 tokens), 1 on `x < y ? 1 : 0`, and 2 on
`make<string, number>(a)`. Product files stayed under 250 lines.
`typescript_preprocess.py` is 249. The slice used 16.8 active minutes.

### 6. Keep the remaining call-type examples on the same mark

Type: Behavior

Status: done

Behavior: The mark from slice 5 covers nested references and
`typeof this.min` in the call lookahead only. Elsewhere
`typeof this.min` stays a qualified reference. The same mark covers
property conditionals, the property logical chain, and calls named
`async`, including parameter defaults. Constructor handling and
`arrow_type_parameter_bounds` stay, using the active initializer's
ternary depth.

Proof: Add those cases beside the slice 5 tests. The call forms score 3.
The nested default is `[3, 0]`. The generic async arrow keeps parameters
`x, y`, line 2 and 14 tokens, and `build` spans lines 1–3 with 16 tokens.
Rerun the field assertions.

Accepted: seven new assertions failed before the call-only query flag
and the async-call confirmation (`slice6-before`, exit 1). After them,
`testCognitivePeerCommaEndsTernary.py` and `testJavaScriptClassFields.py`
passed together (`slice6-after`, exit 0, 38 passed). Nested
`client.async<string, number>` inside `(w = …) => w` scores `[3, 0]`.
The generic async arrow is unchanged. Product style on the touched
reader files passed. The slice used 18.9 active minutes.

### 7. Qualify ordinary files against master

Type: Behavior

Status: done

Behavior: The same inputs on current master and this candidate stay
within the paired runner's 3% bound for `api`, `api-parameters`, and
`api` with the cognitive extension.

Proof: Freeze the corpus in Verification. Run the three workloads one
at a time on a quiet host, each to its own output outside the corpus.
Report each 20-pair 95% interval. Record the disposition of GitHub
PR #800 and do not close it.

Accepted: the frozen corpus has 125 files (46 `.js`, 48 `.ts`, 31
`.tsx`), including the four frontend scripts and the seed cases.
Baseline is `aea5e426`. On a quiet host the 20-pair 95% intervals were
`api` `[0.61, 2.23]`, `api-parameters` `[1.78, 2.54]`, and `api` with
the cognitive extension `[-0.06, 0.62]`, each under 3%
(`slice7-api-4.json`, `slice7-api-parameters-4.json`,
`slice7-cognitive-4.json`). A busier host put cognitive above the
bound; the quiet rerun is the qualification. The cognitive comma check
reads the mark on the token's class, because an instance lookup on
every comma was slower and another comma subclass has no instance
attribute. `nix develop -c python -m pytest` passed 4843 tests and
skipped 6. `nix develop -c make` passed, pylint 9.07. GitHub PR #800
stays open. This slice used 6.0 active minutes.

### 8. Keep remaining generic calls and comparisons apart

Type: Behavior

Status: done

Behavior: A generic call scores the same cognitive complexity as its
inferred form after a less-than comparison and after a type alias with
no semicolon. A comparison against `typeof import.meta` keeps the array
comma as an expression separator. A type query `typeof import("./m")`
inside a call type list keeps that call open. Confirm a call's type
arguments even when an earlier `<` is still being scanned, and even when
a type alias body is still open. `typeof import.meta` is a value, not a
type; `typeof import("./m")` is a type query.

Proof: Show the new cases failing first. In TS and TSX,
`primary ? low < read<string, number>("key") : fallback ? 1 : 2` scores 3,
the same as `read("key")`. After `type Score = number` with no semicolon,
`[primary ? read<string, Score>("score") : fallback ? 1 : 2]` scores 3.
The `typeof import.meta.url` comparison array scores 2. The
`make<typeof import("./m"), number>(a)` call scores 3. Keep
`make<typeof this.min, number>`, the plain generic call, the import.meta
comparison without `typeof`, and the class-field methods. Put the new
cases in a new focused module so `testCognitivePeerCommaEndsTernary.py`
stays at 249 lines. Do not grow `typescript_preprocess.py` past 250 lines
or `typescript_type_annotation.py`. After the repair, slice 7's paired
intervals are stale and must be remeasured before resolving #800.

Accepted: `testCognitiveCallTypeArguments.py` observes the less-than and
semicolonless-alias generic calls at cognitive `[3]`, matching their
inferred forms, the `typeof import.meta.url` array at `[2]`, and
`make<typeof import("./m"), number>(a)` at `[3]` in TS and TSX. Keep cases
stay at `[3]` or `[2]` as named. Class-field `catch` remains CCN 2.
Focused pytest passed 52 tests after the reader change and again after
refactor. Language and cognitive suites passed 3817 tests and skipped 4;
the wider Cognitive glob passed 4135 and skipped 4. Slice 7 paired
intervals remain stale until remeasurement. PR #800 stays open.

## Execution complete

Product advice: no change. Keep current queue order. SEED-091#pr-845
stays waiting until this replacement lands. GitHub PR #800 stays open.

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

Slice 7 owns the [paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md).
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
`/tmp/dough-ci-1000/watch-SWYeH2`. The trunk claim itself is unobserved.
The user granted replanning on 18 Dec 2026 and asked to finish this
story before any reviewer discussion. GitHub PR #864 stays open and
is not sent for review.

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
- The cognitive comma check reads `is_type_argument_comma` on the
  token's class. A plain `str` skips that lookup. Other subclasses
  that spell `,` do not carry the mark.
- `typeof this.min` stays a qualified reference only when
  `TypeArguments` is constructed with `qualify_query_operand=True`.
  That flag is the confirmed-call reader and its lookahead. A call
  named `async` is confirmed in `_read_async_angle` after the generic
  arrow check, and the lookahead is already past `<`.
- A confirmed call type list is recognized in
  `call_type_argument_list`. The preprocess loop marks those commas only
  after that confirmation and resumes the buffered iterator either way.
  Ordinary arithmetic does not call `tee`.
- Slice 4 used 18.6 active minutes (`storyOverruns` 2). It bundled the
  lookahead, both consumers, the full example port, a `tee` trace, corpus
  extraction and three benchmarks. The attempt wrote the comma mark, a
  default-off query flag, two consumer exceptions and unrun tests, and
  left `typescript_preprocess.py` unchanged. That diff is
  `slice4-unfinished.patch` and is not proof. The story stays one
  correction: the user asked to finish the original outcome. Slices 5–7
  replace the overrun slice. Each has one proof loop.
- After `.` or `?.`, the reader stores `_prev_token` as `.`. A completed
  member name or regex literal therefore ends a semicolonless field for
  the next keyword method. `do`, `try` and `else` keep that method only
  when statement dispatch ignores `is_member_name`, as `catch` already
  does.   Call confirmation rejects `import.meta` unless `typeof` owns it,
  so the comparison array stays at cognitive 2.
- Allowing `typeof import.meta` as a type query made
  `this.score < typeof import.meta.url, typeof import.meta.url > (score)`
  confirm as a call. TypeScript parses that `<` as a comparison, and
  `typeof import.meta` is not type syntax. `typeof import("./m")` is.
- After `low <`, TypeArguments stays open, so `read<string, number>` never
  reaches call confirmation. After `type Score = number` with no semicolon,
  the alias body stays open across the next `[`, and preprocess skips that
  confirmation. Confirm the call at `<` in both places.
- Slice 7's paired intervals were measured before the later reader repairs.
  Remeasure against current master before resolving #800.
- Quiet-host 12-launch remeasure against master `b8ce0c6a` and candidate
  `6f6e6e33` used the reconstructed 141-file corpus. Combined `api` passed
  at 1.99% with interval [1.42%, 2.56%]. Combined `api-parameters` was a
  confirmed slowdown at 2.11% with interval [1.18%, 3.04%]. Combined
  cognitive was a confirmed slowdown at 2.39% with interval [1.51%, 3.27%].
  Profiling found a distributed reader cost, not one accidental hotspot.
  Qualification is not claimed. PR #800 stays open.
- After slice 8, `confirmed_call_type_list` owns the `<` lookahead.
  `call_type_argument_list` skips the parenthesized specifier of
  `typeof import("./m")` and still rejects `import.meta`.

## Story obligations

### G1. Comparison against typeof import.meta scores 3
Reported: slice 7 — "typeof import.meta comparison scores 3"
Story clause: "Preserve real expression separators, comparisons and generic async arrow signatures."
Disposition: proved by slice 8: `testCognitiveCallTypeArguments.py` `test_comparison_with_typeof_import_meta_keeps_the_array_separator` observes cognitive `[2]` in TS and TSX through `cogc`.

### G2. Generic calls after less-than or a type alias score 2
Reported: slice 7 — "generic after less than scores 2; generic after type alias scores 2"
Story clause: "TypeScript users get the same cognitive complexity when a call spells out its type arguments as when it infers them."
Disposition: proved by slice 8: `test_generic_call_after_less_than_matches_inferred_call` and `test_generic_call_after_semicolonless_type_alias_matches_inferred_call` observe cognitive `[3]` for the generic and inferred forms in TS and TSX.

### G3. Type query typeof import() does not keep the generic call open
Reported: slice 7 — "make typeof import type query scores 2"
Story clause: "Cover the PR's nested references, type queries and calls named `async`"
Disposition: proved by slice 8: `test_import_type_query_keeps_the_generic_call_open` observes cognitive `[3]` in TS and TSX.

## Plan review

After the second overrun the story boundary was reassessed. Slices 1–3
are a proved field boundary. The remaining comma behavior is the rest of
the same correction, and the user asked to finish that correction rather
than close it early. Former slice 4 is omitted. Slices 5–7 replace it.
Slice 8 repairs the remaining call-type cases found after those slices.
The plan has seven slices. Execution resumes at slice 8.
