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
