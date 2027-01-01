---
id: SEED-108
status: active
scope: one story
---

# SEED-108 — Use the process PR and process issues skills to process the open PR and issues that are new or updated in the past one week. They shall not be draft.

<a id="ad-hoc-work"></a>

### Use the process PR and process issues skills to process the open PR and issues that are new or updated in the past one week. They shall not be draft.

**Identity:** SEED-108#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Use the process PR and process issues skills to process the open PR and issues that are new or updated in the past one week. They shall not be draft.

**Beneficiaries** are Lizard users relying on accurate function boundaries and metrics, and contributors awaiting a decision.

**Scope** covers open issues and open non-draft PRs created or updated between 2026-12-25 02:15:27 and 2027-01-01 02:15:27 UTC. GitHub returned no matching issues and the following 13 PRs. The initial target is `b7f42f051ae216a7e6586d272af682725a040059`.

- [#883](https://github.com/terryyin/lizard/pull/883) `974ad637c86f` — Count a Scala loop with do once
- [#886](https://github.com/terryyin/lizard/pull/886) `b8584255918a` — Count only Scala control structures as nested structures
- [#887](https://github.com/terryyin/lizard/pull/887) `7b7e6fa7d6f6` — Keep a braced else at the level of its unbraced if in Kotlin and Scala
- [#889](https://github.com/terryyin/lizard/pull/889) `d66381f5542d` — End the nesting level of a Rust match guard with its arm
- [#894](https://github.com/terryyin/lizard/pull/894) `4a755b64c847` — Count C# ternaries with a plain name in the middle
- [#895](https://github.com/terryyin/lizard/pull/895) `af50e5b2c65c → 0305cad5ae2c → 6109429ca288` — Find Java methods after a comparison or shift in a field
- [#896](https://github.com/terryyin/lizard/pull/896) `7b7f20e17ac1` — Count nested structures per function in JavaScript and TypeScript
- [#897](https://github.com/terryyin/lizard/pull/897) `55c50ad5626d` — Read function types in TypeScript call type arguments as types
- [#898](https://github.com/terryyin/lizard/pull/898) `6df569591388` — Keep an R function open after a nested function
- [#900](https://github.com/terryyin/lizard/pull/900) `206cc1525bb8` — Stop counting consecutive Kotlin guards without braces as nested
- [#904](https://github.com/terryyin/lizard/pull/904) `3ff6f47f4446` — Do not count Rust lifetime binders as loops
- [#905](https://github.com/terryyin/lizard/pull/905) `cc83c011781a → 791072ddeef2` — Read calls in the braces of a JavaScript case as calls
- [#911](https://github.com/terryyin/lizard/pull/911) `b04497372d56 → ae20e8d6d449` — Fix PHP complexity for nullable types

**Expected outcome** is a decision on each listed change supported by the reported example, nearby controls and the relevant consumers. Check the existing maintenance direction, test the combined result, measure runtime impact and verify hosted checks before merging. Record the reason and next action for any held member.

**Direction.** All 13 fix existing analysis or metric results within the maintenance clause. No public signature, option or output format changes. Names follow ADR 0001, Ubiquitous language for Lizard domain concepts (`docs/adrs/0001-ubiquitous-language-accepted.md`).

**Qualification.** Fifteen drafts were excluded. The most recently updated open issue was #856 on December 15. No matching issue required a repair. Arrows in the list show corrections appended to the original branch history. Before delivery, compare each head, its hosted checks and the resulting tree against the tested batch. Use 12 independent launches of 20 paired observations per workload and the 3% upper confidence bound as a screen for this batch, in addition to the authors’ individual measurements.

The first corrected batch before Java tuning passed 6,869 tests with 6 skipped and passed `make`. In 1,679 inputs including maintained examples, controls and ggplot2 at `58993d85`, the three corrections changed only the six targeted examples. Against the initial master, time changed by +0.65% for the broad CLI (95% interval +0.25% to +1.06%), +1.61% for the API with NS (+0.80% to +2.42%) and +0.66% with ND (−0.003% to +1.32%).

The first-time contributor run for #911 requires maintainer approval. The other 12 together passed 6,855 tests with 6 skipped and passed `make`. The NS corpus includes no PHP and uses the same code. We repeated the two workloads with PHP inputs for the 12-PR subset and measured the updated Java reader separately.

## January 1 outcome

Ten PRs merged with their checked heads and contributor history intact. Two returned to draft and one awaits approval. All ten GitHub Actions pushes succeeded. Master at `00aa0e154df3d076a25341599eac88ee37c983d3` matches every product and test file of the final tested candidate. No comments were posted and no PR was closed manually.

| PR | Merge | Verified outcome |
| --- | --- | --- |
| #883 | `33094354` | Scala `for … do` has CCN 2. A `do … while` with one inner `if` has CCN 3. |
| #886 | `59225839` | A Scala type with `with` and a field called `switch` add no nested structures. |
| #887 | `995a04a6` | A braced `else` shares the unbraced `if` level in Scala and Kotlin. |
| #889 | `a313d1e7` | Two ordinary Rust guards nest under the match independently. |
| #895 | `759414aa` | Methods survive a comparison or left shift in a field and a later call with `>>` or `>>>`. |
| #896 | `a0b158a2` | A callback's own `if` counts once. The outer function resumes its count. |
| #897 | `25086fb3` | TypeScript call type arguments contribute no false callbacks. A TSX callback occurs once. A comparison keeps a real arrow. |
| #898 | `cb39feba` | In ggplot2, `setup_data` covers 215–297 with CCN 14. All four `stackdots` functions end on their own lines. |
| #900 | `03033a93` | Successive Kotlin guards count as siblings. The following function starts with its own count. |
| #904 | `00aa0e15` | Rust `for<'a>` in a bound adds no loop. The following real loop counts. |

**Changes during review.** A comparison followed by `Math.min(p >> 8, 1)` lost a Java method in the proposal. The first correction protected the call's opening parenthesis. Its Java time rose 2.58% (95% interval +1.92% to +3.25%). Profiling led to direct calls to JavaStates on the two hot paths. Commit `6109429c` passed the same workload with unchanged results. The contributor returned #894 and #905 to draft before merge. We excluded both, including the earlier interpolation-depth correction pushed to #905 while ready. The author reported a large-string memory issue on #894 and a Java control slowdown on #905. Leave the drafts with their authors.

**Final proof.** The Nix suite passed 6,629 tests with 6 skipped and `make` passed. Each PR had a successful changes job, Ubuntu Python 3.13 build and proof summary. No web change or Windows label applied. The revised callback assertion caught the deliberately reintroduced wrong count in both TS and TSX. Repeated the affected timings after the optimization and after the draft exclusions. The Java-only result carries over with the same Java path, interpreter and inputs.

| Workload | Inputs | Time change | 95% interval |
| --- | ---: | ---: | --- |
| Broad CLI | 1,289 | +0.01% | −0.44% to +0.47% |
| API with nesting depth | 959 | −0.13% | −0.68% to +0.43% |
| API with nested structures | 958 | +1.54% | +1.13% to +1.95% |
| Java API | 81 | +1.84% | +1.38% to +2.30% |

**Limits.** The focused fixes can expose existing undercounts where two errors canceled. In Rust a braced guard before an arm containing an `if` can now report NS 2 instead of 3. In Kotlin a returned lambda followed by another `if` in the same expression can report 1 instead of 2. Removing the preceding ordinary arm or guard reproduces each low count on both revisions. Separate statement and scope handling is outside these fixes.

**Held.** [SEED-109](SEED-109-php-nullable-review.md#php-nullable-review) owns the remaining approval and delivery for #911. The original PHP fix also swallowed ternaries such as `$ok ? clone $obj : null`. The corrected head checks how a declaration ends and handles attributed reference parameters. It passed local qualification on the merged target. [Run 53076183512](https://github.com/terryyin/lizard/actions/runs/53076183512) remains held by GitHub.
