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
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/054-forgive-bodyless-declarations/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"e8c25d147c6fb4cead85baf54284b4f90e992b889c3115ef8e68c857e995accf","plan":"b1d7207b1b0594bf3501052ac9c05bfc0d58b535b3f277937c62ec0e1deebdc3"}}
```

**Source:** [PR #769](https://github.com/terryyin/lizard/pull/769). Revision requested in a [review comment](https://github.com/terryyin/lizard/pull/769#issuecomment-7279587054) on 2026-11-30 (head `9bd502df`: Kotlin only, with a 4-tuple core `forgive_directive` only Kotlin read). The contributor answered the same day with head `313a095e`: all seven readers fixed, but through ~500 lines of product code (positional directive bookkeeping with `next_token`/`scope_start`/`inline_next`, namespace start tokens, a new `CppStates` with C++ expression heuristics) instead of the requested "drop pending forgiveness when a provisional function is abandoned". The correction lands on the contributor branch (maintainer edits allowed) or as a replacement; take it over if the PR has no acceptable update by 2026-12-14.

**Goal:** a Lizard user who writes `// #lizard forgives` before a declaration
without a body (abstract or interface method, pure virtual, C prototype) sees
the next real function still reported. Today the pending directive silently
forgives that next function in every reader except Rust, hiding a warning the
user never asked to hide. Estimate 1–3 h.

**Scope:**

- One core rule: when a reader reaches a bodyless declaration, the core drops
  the pending forgiveness. Readers only report that point; they keep no
  forgiveness state of their own.
- Readers covered: C, C++, Java, C#, TypeScript, Scala, Swift and Kotlin. Rust
  already behaves correctly and is unchanged.
- Scala today reads a bodyless `def read(): Int` as owning the body of the
  next `def` (reported as `read` with the next function's CCN). Ending the
  bodyless `def` there is required for its key example.
- Pinned by one parametrized test across those languages through
  `analyze_file`.
- Boundary assumption: the directive belongs to the next declaration, as
  documented ("inside a function or before a function"). Any construct a
  reader reads as a provisional function and then abandons spends it, so a
  directive before `Foo x(a);` no longer reaches the function after it.
  Positional tracking of which declaration a directive precedes is not
  undertaken.
- Scope limits: `#lizard forgives(metrics)` and `#lizard forgive global` are
  unchanged; trailing directives on the same line as a declaration keep their
  current behavior.

**Key examples:**

| Language | Code (each followed by `int f(){ if(a) return 1; return 2; }` or the language's equivalent) | Result |
| --- | --- | --- |
| Java | `// #lizard forgives` then `abstract int read();` | `f` reported (today: hidden) |
| C++ | `// #lizard forgives` then `virtual int read() = 0;` | `f` reported |
| C | `// #lizard forgives` then `int read(void);` | `f` reported |
| C# | `// #lizard forgives` then `public abstract int Read();` | `F` reported |
| TypeScript | `// #lizard forgives` then `abstract read(): number;` | `f` reported |
| Scala | `// #lizard forgives` then `def read(): Int` | `f` reported |
| Swift | `// #lizard forgives` in a protocol, then `func read() -> Int` | `f` after the protocol reported |
| Kotlin | `// #lizard forgives` then `abstract fun read(): Int` | `f` after the class reported |

- Unchanged: `// #lizard forgives` before `int f(){…}` forgives `f`, and
  `int g(){…}` after it is still reported.
- Unchanged: `// #lizard forgives` then `@Override` then `public int f(){…}`
  forgives `f`.
- Unchanged (Rust): a directive inside a function body before a nested
  `extern` block keeps forgiving that function; one directly before a
  bodyless `fn` inside the block is spent.
- Boundary: `// #lizard forgives`, `Foo x(a);`, `int f(){…}` reports `f`
  (today: hidden).

<a id="forgive-remaining-bodyless-shapes"></a>

### Forgive directives do not leak past the remaining bodyless shapes

**Identity:** SEED-082#forgive-remaining-bodyless-shapes
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/055-forgive-remaining-bodyless-shapes/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"c8308fc918ba30b72b9bbc80f5aab8c2a0ab38cc459a5dc32d36f2f9b9601902","plan":"f3bece73452cd81564a406af5019ed87ccf1d8119c641ea44bea19b3b78ee942"}}
```

**Source:** retrospective correction of
[SEED-082#forgive-bodyless-declarations](#forgive-bodyless-declarations)
(plan 054, commits `e309575b`..`72455e6a` on `4d49f0aa`). Plan:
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
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/053-nested-ternary-cognitive-brace-languages/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"d530c0455e79f67c78fae1d2e6076cb5bb596cb26d0eaee4f5900ba7e585ac1f","plan":"51d59d17440f92024e7a576ca2fbf2e4cdb27791dbee322c95ad51e59e5da51f"}}
```

**Source:** Found while reviewing [PR #795](https://github.com/terryyin/lizard/pull/795).
Merge `a9154805` delivered the branch transition for the JavaScript family.
At `13011f5c`, the dual-arm examples score 6 in C, C++, Java, C#, PHP, and Swift.

**Goal**

Give Lizard users the same cognitive-complexity charge for equivalent nested
ternaries in brace languages.

**Scope**

- For brace profiles that recognize ternaries, a conditional colon ends the
  completed ternaries in its true arm at the same brace and bracket depth.
  The outer ternary continues to contribute nesting in its false arm. The
  shared cognitive brace counter owns this transition.
- Preserve JavaScript-family recognition of conditional colons, including
  arrow-body boundaries and TypeScript annotations. Preserve recognition of
  existing ternary operators, grouping and statement boundaries, and metrics
  other than cognitive complexity.
- Language syntax and tokenization changes, new operator recognition, and
  repairs to unrelated cognitive scoring are outside this correction.

**Key examples**

- Analyzing a function returning `a ? b ? 1 : 2 : c ? 3 : 4` reports cognitive
  complexity 5 in C, C++, Java, C#, Swift, JavaScript, and TypeScript. The outer
  ternary contributes 1 and each nested arm contributes 2. The PHP example
  `$a ? $b ? 1 : 2 : ($c ? 3 : 4)` also reports 5.
- The false-arm chain `a ? 1 : b ? 2 : c ? 3 : 4` still reports 6 in C because
  each later conditional nests under the one before it. The C header
  `if (a ? b ? 1 : 0 : c ? 0 : 1) {}` reports 6, including the `if`.
- The GNU C expression `a ? b ?: c ? 1 : 2 : d ? 3 : 4` reports 5. The
  omitted-middle operator keeps its current zero charge and its colon leaves
  the enclosing ternary's true arm open. C# `a ? g(value: b ? 1 : 2) : c ? 3 : 4`
  keeps its score of 5 across the named-argument colon.
