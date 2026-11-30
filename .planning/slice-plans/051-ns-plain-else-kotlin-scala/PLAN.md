# Count plain else at its open if level in Kotlin and Scala

**Identity:** SEED-082#ns-plain-else-kotlin-scala

**Source:** [NS plain else in Kotlin and Scala without monkey-patching](../../seeds/SEED-082-deferred-pr-corrections.md#ns-plain-else-kotlin-scala)

## Goal and scope

Analyzing `if (rush) 10 else 0` in Kotlin or Scala reports NS 1 for the
function. A plain alternative continues its open conditional. A braced
conditional still reports NS 1, the reviewed grouped alternative still reports
NS 3, and the reviewed conditional inside a condition still reports NS 2.
The seed gives the complete expressions. Other metrics and other readers keep
their existing behavior. Scala interpolation support belongs to #750.

## Current decisions

- The existing NS state machine owns counting and `else` transitions. Its
  `_after_else` sends a plain branch to `_in_structure_head`, which can pile
  onto an open `if`. Reuse that machine and its branch and scope states. ND
  tracks a distinct metric, and the Kotlin and Scala readers already pass the
  relevant tokens to NS.
- Select any Kotlin and Scala state variation within the existing
  `LizardExtension.__call__` dispatch or its state methods. Track an eligible
  open `if` only for the expression path and reset that state per file. Use
  the ordinary branch handling when a brace, statement boundary, or a
  structure within the condition ends eligibility. Keep the existing grouped
  alternative and `else if` transitions. The [maintainer review](https://github.com/terryyin/lizard/pull/793#issuecomment-7279585767)
  requires ordinary method dispatch and independence from #750.
- The first slice moves the existing indentation-based NS calculation as a
  unit. This leaves room in the 241-line `lizard_ext/lizardns.py` for the
  expression state variation under the post-change refactor file-size check.
  The extension continues to own dispatch and the metric registration.
- Follow [ADR 0001 — Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md)
  for function, language reader, and extension terminology. Use NS for the
  metric delivered here.
- Preserve the seed's contributor handover condition. At takeover, check
  [PR #793](https://github.com/terryyin/lizard/pull/793) for a revision before
  preparing a replacement. The reviewed head is `cf79546b`.

## Decisive premises

Observed in the preparation workspace at `06086c1b` under `nix develop -c`.
Both scratch changes were reverted.

| Consuming operation | Observation |
| --- | --- |
| `FileAnalyzer(get_extensions(['ns'])).analyze_source_code` with a `shippingTier` expression function in a Kotlin file and an equivalent method in a Scala object | In one analyzer instance, the plain expression and grouped then arm each gave NS 2 in both languages. The braced, grouped alternative, and conditional header examples gave NS 1, 3, and 2 respectively. A scratch state variant selected in the existing dispatch changed both plain cases to NS 1 and preserved all three boundary examples, function names, CCN, NLOC, and token counts. |
| Existing NS consumers through pytest | With the scratch expression state variant and no #750 changes, `nix develop -c python -m pytest -q` gave 4,190 passed and 6 skipped. The suite exercises C-family, Python, JavaScript implied semicolons, Kotlin member names, and nested-structure output. |
| Indented Python moved as a unit behind the current entry point | A scratch extraction to `lizard_ext/ns_indented.py` left `lizardns.py` at 199 lines and the helper at 49. Running the Slice 1 focused command gave 91 passed and 2 skipped. |

## Ordered slices

### 1. Keep indentation-based NS in one helper

Type: Structure

Status: planned

Change: Extract the indentation-based Python calculation into
`lizard_ext/ns_indented.py`. Preserve its token iteration, per-function
indentation stack, keyword handling, and the existing dispatch entry. Keep
`LizardExtension` as the extension loaded by `get_extensions(['ns'])`.
This leaves the expression rule in the existing state machine in Slice 2.

Proof: `nix develop -c python -m pytest -q test/testPythonNestedStructures.py test/testNestedStructures.py test/testNestedStructureScopes.py test/testJavaScriptNestedStructures.py test/testOutputHTMLExtensions.py`.
The Python cases exercise calculation through the analyzer. The other
cases exercise ordinary dispatch and how NS reaches its output consumers.

### 2. Reuse the open if level for a plain alternative

Type: Behavior

Status: planned

Behavior: Given a Kotlin or Scala function with a plain `else` that
continues an open `if` expression, analyzing the file reports one NS level
for that pair. A grouped then arm can still lead to a plain alternative.
The reviewed braced, grouped alternative, and nested-condition boundaries
keep the depths in the seed.

Proof: Add parameterized cases in `test/testNestedStructureScopes.py` using
`FileAnalyzer(get_extensions(['ns']))` with real Kotlin and Scala source.
Assert the function name and NS value. The plain example must fail on the
baseline in both languages, and the boundary examples must pass before and
after. Compare function identity and other metrics on the key examples before
and after. Check the NS diff for dispatch and independence from #750. Run
`nix develop -c python -m pytest -q test/testNestedStructureScopes.py test/test_languages/testKotlinMemberNames.py test/test_languages/testKotlin.py test/test_languages/testScala.py`.
Before completing the change, run the full pytest suite and `make` through
Nix under [AGENTS.md](../../../AGENTS.md).

## Plan review

Slice-plan refinement was unnecessary because one behavior slice owns the shared
Kotlin and Scala rule and its proof, and the immediately preceding extraction
has independent preservation proof. No remaining slice-specific concerns.
