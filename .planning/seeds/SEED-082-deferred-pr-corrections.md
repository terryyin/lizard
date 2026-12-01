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

<a id="python-fstring-format-fields"></a>

### Python f-string format fields and reused quotes, lean tokenizer (PR #771)

**Identity:** SEED-082#python-fstring-format-fields
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/052-python-fstring-format-fields/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"022afacfc9d8efc11f8feef8248c2953933cc3deff20ddc5b1d96e0de956bb36","plan":"b331cfd0bcf1bdf27e0b2f848c93d87f7de3ad1945d895397c9fb0a859e3dbe9"}}
```

**Source:** [PR #771](https://github.com/terryyin/lizard/pull/771).
The [2026-11-30 review](https://github.com/terryyin/lizard/pull/771#issuecomment-7279587811)
requested a smaller default-path fix after inconclusive timing on `1a33dd36`.
The [contributor revision](https://github.com/terryyin/lizard/pull/771#issuecomment-7289735363)
arrived before the 2026-12-14 takeover date. Qualify that contribution, using
`bbc7797b` as the reviewed head.

**Goal.** Python users get accurate CCN and NS when replacement fields contain
format text, reuse the outer quotes, or continue across physical lines.

**Scope.** Correct regular Python analysis while preserving the legacy
`PythonReader.generate_tokens` behavior for callers supplying `addition` or
`token_class`, including pattern precedence and callback arguments. Keep
expression tokens available to the condition counter and preserve function
boundaries and suite counting. Recheck GDScript because it shares the Python
reader. Re-time the revised tokenizer on fixed workloads. Custom hooks retain
the old replacement-field behavior, and full Python grammar support is deferred.

**Key examples.**

- Analyzing `return f"{score:#{8 if padded else 4}x}"` in `show_score` reports
  CCN 2. The `#` is a format flag and the nested field contributes a decision.
  A plain `{id(self):#x}` field counts no decision of its own.
- On CPython v3.14.0, `dataclasses.add_fn` reports CCN 6. In `traceback.py`,
  reusing single quotes in `f'...{_safe_string(e, '__notes__', repr)}'` preserves
  the surrounding function and later suites. `TracebackException.__init__`
  reports NS 4 and `format_exception_only` reports NS 2.
- A multiline field containing a conditional expression contributes to CCN and
  continues its enclosing statement. A following nested `if` and the next
  function retain their own suite counts and boundaries.
- A custom factory scanning `f"{value:#{width}x}" + thing` receives the same
  original-source and field-local matches, in the same order and at the same
  iterator steps as on trunk. A custom quote pattern retains precedence, and
  a combined pattern and factory can still read named capture groups.
