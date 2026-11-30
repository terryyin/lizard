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

<a id="nd-else-if-all-languages"></a>

### ND re-opens else-if bodies in every brace language (PR #754)

**Identity:** SEED-082#nd-else-if-all-languages
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/050-nd-else-if-all-languages/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"459af76d6de17c602c1f2b7f813a01c0507ecc7d7fac69d7f44cbcb28f80ec60","plan":"6cb0f83fde0200f575fd3fecc0013e870f532f031aefbd8ec3c7ff1b79be20bf"}}
```

**Source:** [PR #754](https://github.com/terryyin/lizard/pull/754) head `6da684ca`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/754#issuecomment-7279585160) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14.

**Goal:** users who read or gate on ND (`-END`, `-N`) see the body of an
`else if` counted at the same depth as the body of its `if`, in every language
that writes `else if` with braces, so a nested `if` inside an `else if` body is
no longer under-reported. PR #754 then merges with that complete fix.

**Scope:**

- An `else if` whose previous branch body has closed opens its level again, so
  structures inside its body nest one deeper. A chain `if … else if … else if`
  still adds no depth of its own.
- One ND rule for every reader. `lizard_ext/lizardnd.py` names no language; the
  PR's `_EXPLICIT_BRANCH_ENDS` list goes. "`else` directly before `if`" holds
  across whitespace and line breaks in every reader, including R, whose token
  count includes whitespace.
- Prerequisite: in JS, TS and TSX, a block-bodied arrow function inside a body
  no longer leaves that body's level open. This leak exists on master without
  any `else if`; the arrow's `{` is booked on the enclosing function, so the
  enclosing body's `}` releases the arrow's entry instead of its own.
- Excluded: `elif`, `elsif` and `elseif` languages, and `else if` in Fortran,
  Lua and Ruby, whose ND is already 2 for the nested case; CCN, NS and
  cognitive complexity; the braceless-body leak the PR body mentions when
  several pending levels close together.
- Delivery: commits on the contributor branch (maintainer edits allowed),
  keeping the contributor's commit, then the PR merges under
  `lizard-process-pr` qualification. Execution starts only if the PR has no
  update by 2026-12-14; an update first goes through PR review.

**Key examples** (ND, via the ND extension):

| Code | Master / PR | Expected |
| --- | --- | --- |
| Kotlin `fun f(){ if(a){x()} else if(b){ if(a){y()} } }` | 1 / 1 | 2 |
| The same shape in JS, TS, Scala, Groovy | 1 / 1 | 2 |
| The PR's C++ `allowed(...)` example | 1 / 2 | 2 |
| R, multi-line: `} else if (b) {` then a nested `if` in the body | 1 / 1 | 2 |
| C++ `int fun(){if(a){}else if(b){}else if(c){}}` (#418 chain) | 1 / 1 | 1 |
| C++ `int fun(){if(a)b;else if (c) d;}` | 1 / 1 | 1 |
| JS `function f(r){ if (r.p) { run(x => { return 1; }); } if (r.q) { if (c) { b(); } } }` | 3 / 3 | 2 |
| JS `function f(r){ if (r.p) { run(x => { return 1; }); } else if (r.q) { b(); } }` | 1 / 1, 2 without the list | 1 |

**Plan:** [050-nd-else-if-all-languages](../slice-plans/050-nd-else-if-all-languages/PLAN.md)

<a id="ns-plain-else-kotlin-scala"></a>

### NS plain else in Kotlin and Scala without monkey-patching (PR #793)

**Identity:** SEED-082#ns-plain-else-kotlin-scala
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/051-ns-plain-else-kotlin-scala/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"ac097a0ba78b3fec7ca234ba53e5102feab3aed613b71663218d120a65ea56fa","plan":"60d7aa69eac5fffa97b106217d3390de3065062c740aa4d3b17364dd61c53792"}}
```

**Source:** [PR #793](https://github.com/terryyin/lizard/pull/793) head `cf79546b`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/793#issuecomment-7279585767) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14.

**Goal:** Give Kotlin and Scala users an accurate NS value for conditional
expressions. A plain `else` that continues an open `if` reuses its level.

**Scope:** Use the existing NS dispatch and state machine to handle the open
`if` case. The correction keeps dispatch inside `LizardExtension.__call__`
or its state methods and works on master independently of #750. It preserves
the reviewed branch boundaries, the other NS reader paths, and the other
function metrics. Scala interpolation support and broader changes to how
NS matches conditional branches are outside this correction.

**Key examples**

- Analyzing a Kotlin or Scala `shippingTier` function with the expression
  `if (rush) 10 else 0` reports NS 1. The current analyzer reports NS 2.
- With `if (rush) { 10 } else { 0 }`, the function still reports NS 1.
- With `if (rush) 10 else if (pickup) 0 else (5 + (if (heavy) { if (insured) 4 else 3 } else 2))`,
  the function still reports NS 3.
- With `if (if (pickup) heavy else insured) 4 else 2`, the function still
  reports NS 2.

The maintainer review of `cf79546b` confirmed the behavior on Kotlin and
Scala corpora and requested two structural changes. The PR wraps
`LizardExtension.__call__` at module scope and reads Scala interpolation
attributes provided only by the unmerged #750.

<a id="java-ternary-field-initializers"></a>

### Java ternary field initializers keep following methods (PR #757)

**Identity:** SEED-082#java-ternary-field-initializers
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"unselected"}
```

**Source:** [PR #757](https://github.com/terryyin/lizard/pull/757), reviewed at head `4a814ca2`. Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/757#issuecomment-7279586487) on 2026-11-30; take the correction over if the PR has no update by 2026-12-14. The contributor updated the PR to head `555c9ed1` the same day.

**Goal:** Java users see a constructor or method that follows a field
initialised with a conditional expression (`cond ? a() : b`) reported under its
own name and lines, whatever the expression after `:` is. Today those fields
fold the following member into a fake method named after the call before `:`,
which hides that member's CCN and distorts the class's function list. PR #757
then merges with that complete fix.

**Scope:**

- Java has no constructor initializer list. Its reader handles `:` after a
  declaration's `)` itself, so the shared C-like reader never starts the C++
  initializer-list path for Java. No ternary flag or per-alternative fallback
  states.
- Unchanged: Java `:` in enhanced `for`, `assert … : …`, switch labels and
  record patterns inside method bodies; other C-like languages' initializer
  lists.
- Excluded: Unicode-escaped text-block delimiters. They go in a separate PR.
- Delivery: the contributor's update `555c9ed1` already takes this approach.
  It touches only `lizard_languages/java.py` (`JavaStates._state_dec_to_imp`)
  and `testJava.py`. Under this seed's rule, an update goes through PR review
  first (`lizard-process-pr`), and a takeover happens only if that review
  rejects it.

**Key examples** (function name, start–end line):

| Code | Master `26fca478` | Expected (PR `555c9ed1`) |
| --- | --- | --- |
| `class A1 { private final String a = flag ? load() : compute();` / `A1() { if (x) {} } }` | `A1::load` 1–2 | `A1::A1` 2–2, CCN 2 |
| Same with `: Y.CONST`, `: y[0]`, `: x + y`, `: List.of(1).size()`, `: () -> {…}`, `: g ? 2 : 3` | fake `load` | constructor kept |
| `? load() : null`, `? readScale() : -1` (the PR's original cases) | fake method | constructor kept |
| `for (String s : list()) {}`, `assert check(x) : msg();`, `case Point(int x, int y):` in a method | correct | unchanged |

Probe on 2026-11-30: `555c9ed1` gives the expected result for every row, merges
cleanly with master `9dc55406`, passes the full suite (4196 passed) and has
green CI.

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
