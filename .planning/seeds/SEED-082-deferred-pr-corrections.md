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

<a id="scala-typeless-abstract-def"></a>

### A typeless abstract Scala def does not hide the next function

**Identity:** SEED-082#scala-typeless-abstract-def
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/056-scala-typeless-abstract-def/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"aa4e9560d17fdf0fe480e2426446d91df8f712d7f9b04f1ad9a8663fabff0bcc","plan":"bfe485a478d71960e89869984a9e694fe73aff6a32f37b9a6bb7473d7b664e01"}}
```

**Source:** retrospective correction of
SEED-082#forgive-remaining-bodyless-shapes (story and plan 055 at
`ec686de95fc69c557e988fd6035f62e318f2b0ce:.planning/seeds/SEED-082-deferred-pr-corrections.md`
and `ec686de95fc69c557e988fd6035f62e318f2b0ce:.planning/slice-plans/055-forgive-remaining-bodyless-shapes/PLAN.md`;
commits `14d58e02`, `8e1cebfc`, `82b33ecc` on `776b10a0`). The slice 3 refactor pass found it.
It is pre-existing: the same shapes report `[]` at `e78b73f9`. Plan:
[056-scala-typeless-abstract-def](../slice-plans/056-scala-typeless-abstract-def/PLAN.md).

**Goal:** a Lizard user analyzing a Scala trait with a parameterless abstract
`def` that has no result type (`def size`) sees the next function reported,
with or without a forgive directive. Today
`trait A {\ndef size\ndef f(): Int = {…}\n}` and `trait A { def size }`
followed by `def f()…` report `[]`.

**Scope:** the Scala reader's parameterless branch reads its next token in
the enclosing scope, as Go-like bodyless declarations already do. Every other
parameterless shape (`def size: Int`, `def size = 1`, `def run {…}`), the
directive rules of plan 055 and the enclosing function's metrics keep their
current results.
