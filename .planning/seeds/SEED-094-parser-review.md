---
id: SEED-094
status: active
scope: parser corrections from the December 18 review
---

# SEED-094 — Parser corrections from the December 18 review

<a id="and-before-assignment"></a>

### Preserve logical AND before assignments inside calls

**Identity:** SEED-094#and-before-assignment

**Goal** — C and C++ users should see every short-circuit decision.
[PR #721](https://github.com/terryyin/lizard/pull/721) at `8bedf200` fixes
the loop in the report (CCN 2 → 3). Both master and the PR still give CCN 1
for `bool f(){return ok && test(y = 1);}`. The comparison spelling
`test(y == 1)` gives the expected 2.

**Scope and examples** — Distinguish an expression from a reference
declaration before deducting the point for `&&`. The nested assignment must
also count in `bool x = a && f(y = 1);`. Keep CCN 3 for the PR's
`if (ok && test(y = 1)) {}` and 1 for a function with a defaulted rvalue
reference and an empty body. Preserve the next function and compare C and
C++ performance on ordinary declarations as well as the new examples.

<a id="qualify-parser-prs"></a>

### Qualify the remaining parser fixes on a quiet host

**Identity:** SEED-094#qualify-parser-prs

**Goal** — Lizard users should get the corrected metrics without slowing
ordinary analysis. Contributors need a decision against the master their
changes would enter. Keep the following examples and nearby controls.

- [#696](https://github.com/terryyin/lizard/pull/696) at `90e851ae`.
  In JS and TS, `useBase ? super.supports() : false` must count one cognitive
  decision. Java `List<? super Integer>` adds none. Measured JS/TS cognitive
  interval −0.04% to +8.94% with some batches under a second. Reconcile with
  the current brace counter and check the existing language profile before
  adding a dependency on the TypeScript reader in shared ternary handling.
- [#831](https://github.com/terryyin/lizard/pull/831) at `34bb5290`.
  Kotlin `if` inside `else if` gives nesting depth 2 instead of 1. A following
  empty function remains at depth 0. Kotlin ND interval −1.84% to +6.11%.
  Keep one solution for this and #808, which address the same defect.
  Verify ordinary tokenization with and without directives, and recheck
  expression groups alongside the other Kotlin and ND changes.

**Scope** — Reproduce against current master, then measure the affected
APIs and mixed CLI with the paired runner. Use longer calibrated batches
when any fall below one second. Resolve regressions before merging. Refresh
the exact head, simulated tree and applicable hosted checks for each PR.
The December review's local intervals are 95% intervals for elapsed time
relative to `6a2d7fc4`. Positive numbers indicate slower analysis.
