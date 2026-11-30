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

**Source:** [PR #771](https://github.com/terryyin/lizard/pull/771) head `1a33dd36`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/771#issuecomment-7279587811) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14.

**Expected:** the PR's behavior (e.g. CPython `dataclasses.add_fn` CCN 6;
`traceback.py` NS restored after `f'...{_safe_string(e, '__notes__', repr)}'`;
`{id(self):#x}` not read as a comment) with the default tokenizer path fixed and
the existing path kept when a custom `token_class`/`addition` is supplied.

**Actual with PR:** correct behavior, but `python_tokens.py` grows ~100→540 lines,
mostly to replay the `token_class`/`addition` callback contract inside f-string
fields, which no production caller uses; timing inconclusive on a loaded host.
Estimate 2–4 h, then re-time.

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
