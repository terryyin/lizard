---
id: SEED-094
status: active
scope: parser corrections from the December 18 review
---

# SEED-094 — Parser corrections from the December 18 review

<a id="and-before-assignment"></a>

### Preserve logical AND before assignments inside calls

**Identity:** SEED-094#and-before-assignment
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/060-logical-and-call-assignments/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"9f64e9294f1c86f734536a2c6c4b005fb11204fd2a1389731ed1347e4ce99bcf","plan":"fd877e2dc8690078945e0e3f5c07de6de31846ee2e4ae3ca44dabeb171f61540"}}
```

**Goal** — C and C++ users can trust a function's CCN when the right operand
of `&&` calls a function with an assignment in an argument. The decision to
evaluate the call contributes one point. The assignment itself adds none.

**Scope** — Count the logical operator in returns, initializers and control
conditions, including an assignment in a later argument. Keep C++ rvalue
references free of decision points and preserve the next function. Compare
C and C++ analysis time on ordinary declarations and on these examples on a
quiet host. Other operand forms and PR disposition are outside this story.

**Key examples** — Analyze each fragment in its own function followed by
`void after(){}`. In every case `after` remains a separate function at CCN 1.

| Fragment | Enclosing function's CCN |
| --- | --- |
| `return ok && test(y = 1);` or `return ok && test(y == 1);` | 2 |
| `return test(y = 1);` | 1 |
| `bool x = a && f(y = 1);` | 2 |
| `if (ok && test(y = 1)) {}` | 3 |
| `for (; height > 0 && ranked(key, lower = node->lower); --height) { node = lower; }` | 3 |
| C++ only, `void take(Value&& v = fallback()){}` or a body declaring `Value&& read(Value = fallback());` | 1 |

[PR #721](https://github.com/terryyin/lizard/pull/721) at `8bedf200` corrects
the reported loop, but still gives the assignment in the return example CCN 1.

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
