# Correct Python f-string metrics with the default tokenizer

**Identity:** SEED-082#python-fstring-format-fields

**Source:** [Python f-string format fields and reused quotes](../../seeds/SEED-082-deferred-pr-corrections.md#python-fstring-format-fields)

## Goal and scope

Deliver the seed's CCN, NS, and function-boundary examples with the revised
[PR #771](https://github.com/terryyin/lizard/pull/771). Preserve the legacy
match and iterator behavior when callers supply a custom tokenizer pattern or
factory. Keep GDScript on its language's token path. The seed defers general
grammar expansion and new replacement-field support for custom hooks.

## Current decisions

- The contributor revised the PR on November 30. Start from the current
  contributor head, preserving its history, and refresh the comparison with
  fetched trunk. This plan reviewed `bbc7797b469c0a5430523b0b31cbf201432ba741`.
  If the head has advanced, compare its relevant production code and proof
  before applying either slice. If the fix is already on trunk, qualify that
  result and close the story without a duplicate patch. Apply the existing
  [PR qualification and disposition workflow](../../../.agents/skills/lizard-process-pr/SKILL.md)
  to any authorized contributor-branch update and exact-head merge.
- The Python token generator owns replacement-field boundaries and reuses
  `compiled_token_pattern` for Python expression tokens. Format text is
  literal and nested replacement fields return to the expression scanner.
  Keep one legacy entry for explicit hooks with the existing match arguments
  and pattern precedence. The old callback replay at `1a33dd36` is absent
  from the revised head. GDScript shares the legacy scanner without Python
  interpolation. This keeps the change within the existing language readers
  and preserves the shared tokenizer API.
- Python preprocessing already tracks when indentation starts a statement.
  Use that signal for the indentation-based NS path to distinguish a suite
  from a continuation after a replacement-field newline. The NS extension
  still owns counting. This follows
  [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  for tokens, language readers, CCN, and functions.
- Run the full `nix develop -c python -m pytest` and `nix develop -c make`
  on the final integrated candidate under [AGENTS.md](../../../AGENTS.md).
  Apply the [post-change file-size check](../../../.agents/skills/dough-post-change-refactor/references/refactor-checks.md#file-size)
  along the ownership seams in the slices.

## Decisive premises

Observed on December 1, 2026 in the preparation workspace at `65ce20fb` and in
scratch Git archives of `bbc7797b` and its clean merge tree with that trunk.
Commands used `nix develop -c` with Python 3.9.11. The program inputs were
source strings and the files from [CPython v3.14.0](https://github.com/python/cpython/tree/v3.14.0).

| Consuming operation | Result |
| --- | --- |
| `analyze_file.analyze_source_code` on the PR's reused-quote `render` example and `FileAnalyzer(get_extensions(['ns'])).analyze_source_code` on `show_score` and the CPython files | `render` and `show_score` each go from CCN 1 to 2. `render` still ends on line 2 and `next_step` on line 5. In CPython, `add_fn` goes from 5 to 6 and `test_format_specifier_expressions` from 1 to 2. In a plain hex-format example, the tokenizer changes the bare `#x` token to quoted format text and CCN stays 1. |
| `FileAnalyzer(get_extensions(['ns'])).analyze_source_code` on the continued field and `traceback.py` | The example uses an unindented multiline field inside an `if`, followed by another `if` in that suite and a second function. The enclosing function's (end line, CCN, NS) goes from (3, 2, 1) to (8, 4, 2). The next function stays on lines 10–11. `TracebackException.__init__` goes from NS 1 to 4 and `format_exception_only` from 0 to 2. All 71 functions retain their names and boundaries. |
| `PythonReader.generate_tokens` with factory only, pattern only, and both | Both revisions give the same tokens and callback traces. The factory-only case yields the legacy `#{width}x` token. The quote pattern still takes precedence. For the combined call, the tail's named capture survives while the field-local match has no group name. Compared spans, original source strings, scan bounds, match order, and callbacks through the first `next()`. |
| Focused pytest on f-strings, Python soft keywords, Python NS, and GDScript. Full pytest and `make` on the revised head, then full pytest on the merge tree | 90 focused tests passed. Revised head: 4,219 passed, 6 skipped and `make` exited 0. Merge tree: 4,233 passed, 6 skipped, with the same seed metrics. The archived candidate is a preparation observation. Repeat the applicable checks for the final tree. |
| `python -I lizard_measurement.py` using the paired runner's API and CLI worker profiles with `ns` | Both revisions completed observation, one work loop, and a stable second observation for 134 Python files through API and 138 Python/JSX files through CLI. The corpus used the Python code in `lizard_languages/`, `lizard_core/`, `lizard_ext/` and the three CPython reproducer files. CLI added the JSX files in `website/frontend/src/`. These runs establish the measurement route. Paired timing remains final-candidate proof. |

## Ordered slices

Execution uses `codex/python-f-string-format-fields-lean-tokenizer-pr` in
Story Branch Mode with `origin/master` as the integration target. The published
Take is `aadf2102`. GitHub Actions observes the execution branch through
`python-app.yml` with coordinator `codex-27e988e9` and mailbox
`/tmp/dough-ci-501/watch-af2oaL`.

### 1. Read Python replacement fields in their lexical context

Type: Behavior

Status: done

Behavior: Analyze Python f-strings that reuse quotes or contain nested format
fields. The expression scanner delivers the reviewed decisions to CCN and the
format flag stays literal. Explicit caller hooks continue receiving the
legacy matches and GDScript uses its ordinary reader path.

Proof: Compare the seed's dynamic-width and reused-quote cases on trunk and
the candidate through `analyze_file.analyze_source_code`. Confirm the
`dataclasses.py` and `test_fstring.py` CCN changes and the plain hex-format
control. The imported PR tests already demonstrate the red/green boundaries.
Keep the callback trace, named patterns, and lazy argument checks through
`PythonReader.generate_tokens`. Run the Python tokenizer and f-string tests
and `test/test_languages/testGDScript.py`.

Structure within this slice follows the tokenizer modes already present in
the contribution. Separate the default, source-aware replacement-field
scanner from the existing custom-hook token path in the 319-line
`python_tokens.py`. Preserve the shared token types and entry point. Divide
the 566-line f-string test file by analyzed behavior and legacy tokenizer
contract. Within the legacy tests, match selection and factory transformations
provide two focused groups. Move existing multiline continuation cases with
their assertions intact into the suite/statement group used by slice 2.
Keep each changed file within the post-change size check and verify collected
test IDs after the moves.

**Execution proof.** PR #771 advanced to `88554ed8` by merging `master`. Relative
to `bbc7797b`, the change to the NS extension came from trunk. The tokenizer,
Python reader, GDScript reader and f-string tests retained their reviewed
contents. The clean integration at `2c72831d` preserves contributor history.
The source-aware scanner and legacy match scanner share token types and the
applicable lexical rules. The 54 focused tests passed, and collection
confirmed all 42 f-string methods and their original bodies survived the moves.
Against `aadf2102`, dynamic width and reused quotes each increased CCN from 1
to 2, and the plain hex-format control kept CCN 1 with quoted format text.
`dataclasses.add_fn` moved from CCN 5 to 6, and
`test_format_specifier_expressions` from 1 to 2. Function boundaries in the
reused-quote example stayed fixed. Pattern and factory tokens, callback spans,
source buffers, scan bounds, named captures, order and behavior at the first
`next()` matched trunk. GDScript still emitted the whole quoted token.
The independent refactor derived the nested-string matcher from the shared
prefix set and preserved spans and groups across 16,542 prefix contexts.

### 2. Preserve Python suite boundaries across replacement fields

Type: Behavior

Status: done

Behavior: Analyze a multiline replacement field within a Python suite. Field
expressions still contribute decisions, and continued lines preserve
surrounding indentation, subsequent suites, and the following function.
Interpolated `match` subjects and `case` guards preserve statement-level
classification and modified CCN.

Proof: Use the PR's continuation cases and the seed's `traceback.py` and
multiline examples through `FileAnalyzer(get_extensions(['ns']))`. Run the
Python NS, parameter, soft keyword and f-string suites, and the existing
non-Python NS tests that exercise shared dispatch. Extract the indentation-based
NS calculation from the 264-line `lizardns.py` as a unit, including its open
levels update. Keep registration and dispatch at the existing extension
entry point. Divide the 310-line soft-keyword test file along its existing
identifier-versus-pattern-statement groups. Keep the collected cases and
assertions, including those that exercise the modified extension.

On the resulting merge candidate, run the full local gates above, then apply
the [paired benchmark procedure](../../../.agents/skills/lizard-process-pr/references/performance.md).
Freeze the three CPython files and the tracked Python and JSX inputs described
above. Set up independent source checkouts at the fetched target and its
integration with the final contributor head. Run `paired_benchmark.py` serially
with `--workload api --extension ns` on the Python corpus and
`--workload cli --extension ns` on the combined corpus. Record the paired
interval, host load, and revisions for each. Explain any material slowdown
before acceptance and repeat inconclusive measurement on a quiet host.
Keep the final candidate at the ordinary PR review and hosted-check gates.

**Execution proof.** Slice 1 was accepted on the story branch at `a8c3d59c`.
The NS extension still dispatches by reader, and the extracted indentation
scan owns per-function open levels. The 409 focused tests passed with two
existing skips, and 10 extension registration and output tests passed. The
22 soft-keyword cases kept their class and method identities and both class
bodies were preserved. In the continuation example, `render` now ends on
line 8 with CCN 4 and NS 2, and the next function stays on lines 10–11.
In CPython's `traceback.py`, `TracebackException.__init__` moved from NS 1 to
4 and `format_exception_only` from 0 to 2. All 71 function names and
boundaries matched trunk. The complete seed and hook observations matched
the pre-extraction Python output.

Full pytest and `make` each passed with 4,233 tests and six skips. The paired
measurements compare `aadf2102` with the source and test snapshot `294f7cc0`
on the 134-file API corpus and 138-file CLI corpus, with `ns` enabled. Initial
95% intervals were −11.01% to +4.95% for API and −9.41% to +4.15% for CLI.
The corresponding one-minute loads rose from 5.98 to 10.96 and from 10.96
to 17.20. Both intervals crossed the runner's 3% upper bound. The longer
repetitions use 24 pairs with the same revisions, source hashes and corpora.
The API repetition passed with an interval of −13.44% to −8.59% and
one-minute loads of 12.52 before and 11.22 after. The CLI repetition was
centered at −0.26% with an interval of −6.73% to +6.66% and loads of 10.73
before and 14.15 after. An eight-pair scheduling diagnostic found greater
wall-time variability under utility scheduling. The next CLI run used
the normal scheduler, a quieter starting window and 48 pairs. It passed
with an interval of −10.28% to −2.07%, one-minute loads of 6.62 before and
9.52 after, and stable pre/post observations on both revisions. PR #771's
exact contributor head `88554ed8` retained successful applicable hosted
checks. The story branch's final revision has its own hosted check.

## Concern evidence

Refinement was unnecessary. Both slices build on exercised candidate code.
The first owns the lexical decision and hook contract. The second owns the
reader and extension behavior when those tokens span physical lines. The
benchmarks and full-suite checks belong to the final integrated candidate.
This review found no remaining slice-specific concern.

## Integration validation

The second slice was accepted on the story branch at `d8b31be8`. Its source
and test tree matches the benchmark snapshot `294f7cc0`. While that proof
ran, trunk advanced to `7428345e` and included PR #784. Its JavaScript
and TypeScript readers can affect the JSX entries in the frozen CLI corpus.
The Python analyzer, readers, NS extension and API workload are unchanged
by that advance. Renew the full integrated checks and paired CLI proof on
the combined tree before publishing to trunk.

The combined source and test snapshot `a322dc50` passed full pytest and
`make` with 4,281 tests and six skips. The paired CLI comparison with
`7428345e` passed across 48 pairs with a 95% interval of −7.12% to +1.05%
and a point estimate of −3.12%. One-minute host load was 7.53 before and
7.20 after. The fixed 138-file corpus and both CLI observation hashes
were verified through the complete run.

Trunk then advanced to `e3bcd2df` with a cognitive-complexity-only change.
The API and CLI workloads select `ns`. The extension loader loads only the
requested metric, so neither workload imports the changed cognitive modules.
The paired evidence still applies. The final integration check compares the
candidate with the combined source and test snapshot `7d574ce7`.

GitHub Actions run `46538900846` passed on story branch revision `8d1d8224`.
The Intent Coverage scratch check at that revision confirmed that the
relocated case-guard test catches an early function ending caused by
treating a continued replacement-field line as a statement start. The
baseline and restored checks passed.

## Execution complete

Product advice: no change. The scoped f-string fixes and the existing
custom-hook contract remain aligned with the project's maintenance direction.
