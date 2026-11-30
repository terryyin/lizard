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

<a id="forgive-bodyless-declarations"></a>

### Forgive directives do not leak past bodyless declarations (PR #769)

**Identity:** SEED-082#forgive-bodyless-declarations

**Source:** [PR #769](https://github.com/terryyin/lizard/pull/769) head `9bd502df`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/769#issuecomment-7279587054) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14.

**Expected:** `// #lizard forgives` before Java `abstract int read();`, C++
`virtual int read() = 0;`, C#, TypeScript, Scala, Swift or Kotlin bodyless
declarations forgives nothing else; the core drops pending forgiveness when a
provisional function is abandoned, for all languages.

**Actual with PR:** only Kotlin fixed; the core records a 4-tuple
`forgive_directive` for every language that only Kotlin reads. Estimate 1–3 h.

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

<a id="quoted-key-arrow-parameters"></a>

### Quoted-key arrow parameters through the existing key owner (PR #784)

**Identity:** SEED-082#quoted-key-arrow-parameters

**Source:** [PR #784](https://github.com/terryyin/lizard/pull/784) head `377c6102`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/784#issuecomment-7279588338) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14.

**Expected:** quoted property keys (`'q': <T>(a, b) => …`) reuse the
identifier-key/binding path; CogC for `'q1': (a = x || y, b) => …` equals the
unquoted key's (1).

**Actual with PR:** behavior otherwise correct (18 red/green tests), but it
splits `TypeScriptStates` into private `_Builtin*` subclasses with a `__call__`
swap and a parallel `_property_formals` tracker; quoted-key CogC is 0.
Estimate 1–2 h.

<a id="nested-ternary-cognitive-brace-languages"></a>

### Nested ternary false-arm cognitive nesting in C, Java and other brace languages

**Identity:** SEED-082#nested-ternary-cognitive-brace-languages

**Source:** found while reviewing [PR #795](https://github.com/terryyin/lizard/pull/795)
(merged in SEED-081 for JS/TS only).

**Expected:** `a ? b ? 1 : 2 : c ? 3 : 4` scores cognitive 5 in C and Java, as JS/TS
now do; the false-arm closure lives in `cognitive_brace` for every
`profile.ternary` language.

**Actual:** 6 in C and Java (likely C++, C#, PHP too). Estimate 1–2 h.
