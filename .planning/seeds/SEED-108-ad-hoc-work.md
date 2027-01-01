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
- [#895](https://github.com/terryyin/lizard/pull/895) `af50e5b2c65c → 0305cad5ae2c` — Find Java methods after a comparison or shift in a field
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

The full corrected batch passed 6,869 tests with 6 skipped and passed `make`. In 1,679 inputs including maintained examples, controls and ggplot2 at `58993d85`, the three corrections changed only the six targeted examples. Against the initial master, time changed by +0.65% for the broad CLI (95% interval +0.25% to +1.06%), +1.61% for the API with NS (+0.80% to +2.42%) and +0.66% with ND (−0.003% to +1.32%).

The first-time contributor run for #911 requires maintainer approval. The other 12 together passed 6,855 tests with 6 skipped and passed `make`. The NS corpus includes no PHP and uses the same code. Remeasure the two workloads with PHP inputs for the 12-PR subset, and measure the updated Java reader separately.
