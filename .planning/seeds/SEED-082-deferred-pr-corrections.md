---
id: SEED-082
status: active
scope: deferred contributor PR corrections from SEED-081
---

# SEED-082 — Deferred corrections for SEED-081 contributor PRs

Each story below is a real defect fixed incompletely or with an unacceptable
mechanism by an open contributor PR. The PR stays open and unmerged until the
correction lands, on the contributor branch (maintainer edits allowed) or as a
replacement. Beneficiary: Lizard users who read the affected metric. Each
correction exceeded SEED-081's 15-minute correction bound. Baseline for every
reproducer: master `26fca478`.

<a id="forgive-remaining-bodyless-shapes"></a>

### Forgive directives do not leak past the remaining bodyless shapes

**Identity:** SEED-082#forgive-remaining-bodyless-shapes
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/055-forgive-remaining-bodyless-shapes/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"c8308fc918ba30b72b9bbc80f5aab8c2a0ab38cc459a5dc32d36f2f9b9601902","plan":"f3bece73452cd81564a406af5019ed87ccf1d8119c641ea44bea19b3b78ee942"}}
```

**Source:** retrospective correction of
SEED-082#forgive-bodyless-declarations (recover the story and plan 054 at
`6097e831fa79825e76cc4c9902c54a4c417c601e`; commits `e309575b`..`403cffef` on `4d49f0aa`). Plan:
[055-forgive-remaining-bodyless-shapes](../slice-plans/055-forgive-remaining-bodyless-shapes/PLAN.md).

**Goal:** a Lizard user who writes `// #lizard forgives` before a C++ method
declared with a trailing `override` or `final`, a TypeScript interface or
object-type method signature, a TypeScript `declare function`, or a
parameterless Scala `def` sees the next real function still reported, as the
original story promised for bodyless declarations. Each shape leaked already
before plan 054 and still leaks.

**Scope:** the C-like, TypeScript and Scala readers report these bodyless
points through the existing `abandon_declaration()`; no new core rule. The
original story's boundary assumption, exclusions and preserved examples stand.
C++ `override final` together (two trailing words) is excluded.
