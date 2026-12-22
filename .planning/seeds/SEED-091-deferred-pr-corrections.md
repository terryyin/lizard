---
id: SEED-091
status: active
scope: corrections deferred from the SEED-089 weekly PR review
---

# SEED-091 — Corrections deferred from the December 15 PR review

Each story below comes from a pull request that
SEED-089#ad-hoc-work reviewed and left
open. Each PR stays open for one of three reasons: its correction needs more
than the batch's 15-minute limit, it measurably slowed analysis, or its
performance measurement was inconclusive.
**Beneficiary:** Lizard users of the named language and metric, and the
contributor, who needs a merged or closed outcome for the PR. Each outcome
can be evaluated through `analyze_file` or the CLI. The correction may land
on the contributor's branch or as a replacement.

<a id="pr-800-ts-call-type-arguments"></a>

### Count TypeScript call type arguments without losing keyword-named methods

**Identity:** SEED-091#pr-800-ts-call-type-arguments
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/061-typescript-call-type-arguments/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"5b79168752f05cee8821ddf7d42310a07e01c60d0511459332e5c301487d0b96","plan":"05bcd3884dc2558acda88b57f634d2784a90643b58337c73c9640d89a39aaeed"}}
```

**Source:** [PR #800](https://github.com/terryyin/lizard/pull/800) at
`9aaffa7a`.

**Goal** — TypeScript users get the same cognitive complexity when a call
spells out its type arguments as when it infers them. They can still see
the next class method and its CCN, even when its name is a keyword.

**Scope** — First recognize the next method after a complete class field
without a semicolon. Then keep the surrounding conditional and property
value open across commas in TS and TSX call type arguments. Preserve real
expression separators, comparisons and generic async arrow signatures.
Cover the PR's nested references, type queries and calls named `async`,
including parameter defaults. General type parsing and unrelated automatic
semicolon insertion cases are outside this correction.

Use the reader's selective lookahead and resume the buffered iterator.
Wrapping every JS/TS token in `tee` charges ordinary files for rare syntax.
Qualify the replacement against master on a quiet host with paired JS/TS
`api`, `api-parameters` and cognitive API measurements before resolving #800.

**Key examples**

- Analyze `class K { n = 1\n catch(e) { if (e) {} } }` with a line break
  before `catch`. Report `catch` once with CCN 2. Replacing `1` with
  `new Map<string, number>()` must give the same result.
- With `-Ecognitive`, returning
  `primary ? make<string, number>(a) : fallback ? 1 : 2` scores 3. The
  fallback conditional is nested, just as it is with `make(a)`.
- Returning `[p ? 1 : score < low + 1, high > (score) ? 2 : 3]` scores 2.
  The comma separates array elements, so the conditionals are siblings.

<a id="pr-845-modified-ccn"></a>

### Keep type-only syntax in call type arguments out of TypeScript metrics

**Identity:** SEED-091#pr-845-modified-ccn
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/077-call-type-argument-syntax/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"c3503d038d24a9187c929fc73eaa67b9c472cf4218823b6ed50de08bb3f212e2","plan":"c43c741ec9ddebd5d1d7cd856a503ce175d13c8b64fd47adfa70fae17edd98a6"}}
```
```json dough-story-dependencies
{"schemaVersion":1,"identity":"SEED-091#pr-845-modified-ccn","dependencies":[{"supplier":{"identity":"SEED-091#pr-800-ts-call-type-arguments","href":"seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments"},"implementation":"The TypeScript reader's confirmed call type list and its marked commas, built on branch cursor/typescript-call-type-arguments-279d.","rationale":"PR #845 and the #800 replacement recognize the same call type lists in the same reader code. The #800 branch moves that code out of typescript.py and typescript_states.py, where #845 conflicts. Building first on master would create a second lookahead and a second mark for the same brackets, and reconciliation would redo this story.","condition":"Master contains the #800 replacement: the TypeScript reader confirms a call's type argument list and marks its commas.","state":"waiting"}]}
```

**Source:** [PR #845](https://github.com/terryyin/lizard/pull/845) at
`c0b1a8cd`. The contributor fixed the modified CCN defect of the December 15
review there on December 19.

**Goal** — TypeScript users get the same metrics for a function whatever
types a generic call in a property value spells out. Syntax inside the call's
type arguments is not runtime code. It adds no decision, nesting or function
and ends no expression. The contributor gets #845 resolved.

**Scope** — Deliver after
[the #800 story](#pr-800-ts-call-type-arguments), on the call type list its
reader confirms. The maintainer decided this order on December 21. #845 and #800
recognize the same lists in the same reader code, and one reader must own
them. #845 at `c0b1a8cd` is the reference for results. Its lookahead is not
ported.

- Cover CCN, cognitive complexity, nesting depth, nested structures and the
  function list in TS, TSX and Vue for the cases of #845 that #800 leaves
  wrong. These are conditional types, method signatures, keyword-named
  members, braces and line breaks between type members.
- Keep modified CCN unchanged for a type member named `case` or `switch`,
  and keep counting a real `switch`.
- The mark on these tokens is consumed by counters every language shares.
  Only the TypeScript family may set it. Show that other readers' results do
  not move.
- Other positions of a generic call, single type arguments and general type
  parsing are not promised here.
- Measure against master with #800 by the
  [paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md):
  12 fresh launches each for `api`, `api` with `ns`, `nd` and `cognitive`, and
  `cli`, each upper bound below 3%. This needs a quiet host.
- Land as a replacement that credits the contributor. Closing #845 and
  commenting need authority when execution starts.

**Key examples**

```ts
function label(title: string, fallback: string) {
  return { text: title || lookup<KEY, string>(options, fallback || "Untitled") };
}
function after(flag: boolean) { return flag ? 1 : 0; }
```

- With `{ focus: () => void; if: boolean; for: number }` as `KEY`, report
  `label` on lines 1–3 with CCN 3, cognitive 2, nesting depth 0 and nested
  structures 0, then `after` on line 4 with CCN 2 and cognitive 1. The #800
  branch at `c1167acb` reports an extra function `focus` and gives `label`
  cognitive 1.
- With `number extends string ? never : number` as `KEY`, the same values.
  The conditional type is not a decision.
- `active ? lookup<() => { label: string }, string>(load, fallback ? "Yes" : "No") : ""`
  as the property value gives `label` nesting depth 2, also when the type
  literal spreads over three lines without separators.
- With `-m`, `return { text: lookup<{ case: boolean }, string>(x, y) };`
  gives its function CCN 1, also for a member named `switch`. A following
  `switch (n) { case 1: ...; case 2: ...; }` function keeps CCN 2.

<a id="pr-750-scala-interpolation"></a>

### Count Scala code inside string interpolation

**Identity:** SEED-091#pr-750-scala-interpolation
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** [PR #750](https://github.com/terryyin/lizard/pull/750) at
`0e56d690`, reviewed on December 22, 2026 under SEED-098.

**Goal** — Scala users get the decisions inside `${...}` counted in the
method that holds the string. Today Lizard skips them. The contributor gets
#750 merged or replaced.

**Scope** — The defect is confirmed on master at `e7c1ae10`, and 11 of the
PR's 102 tests fail there. The PR conflicts with master in `lizardnd.py`, whose
state moved to `nesting_depth_context.py`, and with other PRs of the same
batch. Settle these before it lands:

- #829, now merged, and #750 each add a scanner for nested Scala comments.
  Keep the merged one.
- [#733](#pr-733-statement-breaks) gives Scala a cognitive counter that ends
  logical sequences at line breaks. #750 selects a different counter for Scala.
  Whichever lands second must do both.
- #754 changes how an `else if` reopens its level. #750 saves and restores the
  same pending `else` around an interpolation.
- Measure Scala with `cognitive`, `nd` and `ns` by the paired protocol.

**Key example** — `label` has CCN 2 and `next` CCN 1. Today `label` has 1.

```scala
object Status {
  def label(ok: Boolean): String = s"status: ${if (ok) "ready" else "failed"}"
  def next() = 1
}
```

<a id="pr-774-optional-recursion"></a>

### Tell optional recursion from a call to a parameter of the same name in JavaScript

**Identity:** SEED-091#pr-774-optional-recursion
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** [PR #774](https://github.com/terryyin/lizard/pull/774) at
`dbcb0430`, reviewed on December 22, 2026 under SEED-098.

**Goal** — JavaScript and TypeScript users get a cognitive recursion point
for `name?.()` only when the call reaches the function itself. The contributor
gets #774 merged or replaced.

**Scope** — The defect is confirmed on master at `e7c1ae10`, and 11 of the
PR's tests fail there. Since the PR's base, master gained its own late decision
about bare recursive calls: `possible_recursions` in `cognitive_counter.py`
with `FunctionCallParen` from the reader. #774 adds a second late list,
`optional_recursions`, with separate scope tracking. Give both kinds of call
one owner for the question "is this name shadowed here?" before it lands.
Measure JS and TS with and without `cognitive` by the paired protocol.

**Key examples**

- `function retry({retry: n}) { if (n) return retry?.({retry: n - 1}); }`
  has cognitive complexity 2. The pattern binds `n`, so the call is recursive.
  Today it has 1.
- `function run({run, n}) { if (n) return run?.(n); }` keeps 1. The pattern
  binds `run`.
- In TypeScript, `using recover = lease; recover?.(id);` inside `recover`
  adds nothing.

<a id="pr-733-statement-breaks"></a>

### End logical sequences at statement breaks in Kotlin, Swift and Scala without slowing Scala

**Identity:** SEED-091#pr-733-statement-breaks
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** [PR #733](https://github.com/terryyin/lizard/pull/733) at
`d7562889`, reviewed on December 22, 2026 under SEED-098.

**Goal** — Kotlin, Swift and Scala users get one cognitive point for each
separate logical sequence when two statements follow each other. Today Lizard
joins them. The contributor gets #733 merged or replaced.

**Scope** — The behavior is accepted. The defect is confirmed on master at
`e7c1ae10`, and 7 of the PR's tests fail there. Only the cost holds it back.
With `cognitive` through the API, 12 fresh launches against that master gave:

| Corpus | Change | 95% interval |
|---|---|---|
| Scala | +2.70% | +1.84% to +3.58% |
| Kotlin | +0.80% | +0.11% to +1.49% |
| Swift | +0.35% | -0.71% to +1.42% |
| Go | -0.43% | -0.92% to +0.07% |

Bring the Scala upper bound below 3% and keep the other three there. The PR adds
work to every line start in `scala.py` and to every logical operator in the
infix counter of `cognitive_indent.py`. Measure against current master, on a
quiet host.

**Key examples**

- This Scala method has cognitive complexity 2. Today it has 1.

  ```scala
  def visible(enabled: Boolean, verified: Boolean): Boolean = {
    val ready = enabled && verified
    log(ready)
    ready && enabled
  }
  ```

- This Swift function has 3: one `if` and two AND sequences. Today it has 2.

  ```swift
  func visible(_ enabled: Bool, _ verified: Bool) -> Bool {
      let ready = enabled && verified
      if ready && enabled {
          return true
      }
      return false
  }
  ```

<a id="go-nesting-depth-remainders"></a>

### Give Go `for` headers, `case` clauses and index literals their own nesting depth

**Identity:** SEED-091#go-nesting-depth-remainders
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** What SEED-091#pr-820-go-if-initializers left unpromised when it
landed [PR #820](https://github.com/terryyin/lizard/pull/820) on December
23, 2026, and what its review found. That story's section and plan are in
the history of this file and of `slice-plans/080-go-if-header-nesting/`.

**Goal** — Go users who run `-END` get a nesting depth that follows the
blocks of the function in the cases below as well. Today each of them
reports a level too few or too many.

**Scope** — Not refined. Each case was observed with #820's design on Go
1.23.4's standard library or on a short example:

- A `for` header. `for i := 0; i < n; i++ { if y {…} }` and
  `for _, x := range []int{1, 2} { if y {…} }` report 1. In that library
  6,227 functions have a `for` header with two semicolons, which makes
  this the largest remainder.
- Successive `case` clauses stack a level each. A nested `if` in an
  `else if` body reports 1.
- A brace inside brackets after a name in an `if` header takes the level:
  `if m[key{1, 2}] {` and `if x := f[struct{}](); x {` report 1 for a
  nested `if`. One function of that library, `RecordedSum`, has this form.
- An identifier named `def` or `try` opens a level. `def := g()` with two
  later uses gives 3. This is on master before #820 too.

Keep the bound that SEED-091#pr-820-go-if-initializers met: Go `api` with
and without `nd` stays below a 3% slowdown by the
[paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md).
A reader hook that yields per token through `nesting_depth_tokens` cost
3.19% with `nd` for Go by itself, so that route needs another design.
