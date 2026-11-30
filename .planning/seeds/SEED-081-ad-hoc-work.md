---
id: SEED-081
status: active
scope: one story
---

# SEED-081 — Run the lizard process issue and process…

<a id="ad-hoc-work"></a>

### Run the lizard process issue and process…

**Identity:** SEED-081#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Carry out the work requested in this session.

**Scope (frozen 2026-11-30 09:30 UTC):** open non-draft issues and pull
requests created or updated in the past 48 hours (since 2026-11-28 09:30 UTC).
No issue qualified. 110 open draft PRs titled `WIP:` (#804–#852 and others)
are excluded as not ready by their author; #803 already merged under SEED-080.
Members (all by the same contributor; analyzer fixes):

#707, #739, #751, #754, #757, #762, #764, #765, #766, #769, #771, #777, #778,
#779, #780, #784, #787, #788, #791, #793, #795, #797, #802.

**Outcome:** each member reaches an evidenced disposition (merged, deferred to
a linked correction, unnecessary, or paused for developer approval).

**Dispositions** (baseline `26fca478`; reviewed heads verified unchanged
before merge; hosted CI green on every merged head):

- Merged unchanged (16): #707 `4a86e6f2`, #739 `50c61983`, #802 `084c379f`,
  #797 `e53fe137`, #765 `6fe06579`, #766 `40709a61`, #751 `ee7c15a5`,
  #762 `cd2af40e`, #764 `ad6edc84`, #777 `54723263`, #779 `6a1e09a4`,
  #780 `509fdadf`, #787 `be10c980`, #791 `2b8b6c37`, #778 `73e9bcff`,
  #795 `d1c9cd0e`. All within direction (fix existing behavior). Each PR's
  new tests fail on baseline and pass on its head; discriminating controls
  and following-function boundaries checked on both sides. Existing-test
  changes: #778 strengthens 5 grouped-object cognitive expectations from `[0]`
  to `[1, 0]` and un-skips a test that already passed; #766 flips an
  assertion that pinned the reported wrong behavior. Corpora (Kotlin 2030,
  Scala 835, Java 919, C++ 1733, Python 772, GDScript 462, JS/TS 1689–2334
  files): only intended changes — #707 lowers ND in 340 Kotlin functions
  (nullable `?`), #795 lowers cognitive in 8 nested-ternary JS functions.
  Combined candidate: `make` 4190 passed, 6 skipped, pylint 9.07.
  Performance: wall-clock paired runs were inconclusive at host load 6–12
  (combined JS api +4.5%, CI [−4.2, +14.0]); deterministic bytecode counts,
  combined vs baseline: JS/TS +1.4% (default), +1.7% (ND/NS), +1.9%
  (cognitive); Kotlin ±0%; C++ +0.03%.
- Deferred to linked corrections (left open, unmerged): #754 →
  SEED-082#nd-else-if-all-languages, #793 → SEED-082#ns-plain-else-kotlin-scala,
  #757 → SEED-082#java-ternary-field-initializers, #769 →
  SEED-082#forgive-bodyless-declarations, #771 →
  SEED-082#python-fstring-format-fields, #784 →
  SEED-082#quoted-key-arrow-parameters. Follow-up defect found reviewing
  #795: SEED-082#nested-ternary-cognitive-brace-languages.
- Unnecessary: #788 (head `8e7cf6b5`) — #797 passes all of #788's tests and
  fixes its example with the reader as owner; merging both would leave two
  mechanisms for one concept. Left open, no comment.
