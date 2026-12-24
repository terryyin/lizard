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

<a id="pr-845-modified-ccn"></a>

### Keep type-only syntax in call type arguments out of TypeScript metrics

**Identity:** SEED-091#pr-845-modified-ccn
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/077-call-type-argument-syntax/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"79a69deaf7f30c3ba2558b4afbfec487cb2a0b86d646632c707c0cb2e0c88afc","plan":"18eec99c40ba8dd65f9c83612519c7fd03c7e8f5e60c541edc4d19f502a9c06b"}}
```
```json dough-story-dependencies
{"schemaVersion":1,"identity":"SEED-091#pr-845-modified-ccn","dependencies":[{"supplier":{"identity":"SEED-091#pr-800-ts-call-type-arguments","href":"seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments"},"implementation":"The TypeScript reader's confirmed call type list and its marked commas, built on branch cursor/typescript-call-type-arguments-279d.","rationale":"PR #845 and the #800 replacement recognize the same call type lists in the same reader code. The #800 branch moves that code out of typescript.py and typescript_states.py, where #845 conflicts. Building first on master would create a second lookahead and a second mark for the same brackets, and reconciliation would redo this story.","condition":"Master contains the #800 replacement: the TypeScript reader confirms a call's type argument list and marks its commas.","state":"satisfied","resolution":{"revision":"40f0eb6b922d2ba0a408cb3836e5abd459d70a94","path":".planning/seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments","summary":"Directly satisfied. Master at dcb52b0c83e8e85af4ab5d5c3ccf324906b6abcb contains the #800 replacement recovered from 40f0eb6b922d2ba0a408cb3836e5abd459d70a94. On that tip, FileAnalyzer analysis of TS and TSX confirmed call type lists: make<string, number>(a) and lookup<KEY, string>(...) marked the type-argument comma as _TypeArgumentComma, while parameter commas, array separators, and a comparison stayed unmarked. Seed examples still held: catch after a semicolonless field or Map kept CCN 2; the generic call scored cognitive 3 like the inferred call; the array comparison scored 2.\nCondition satisfied: Master contains the #800 replacement: the TypeScript reader confirms a call's type argument list and marks its commas.\nAccepted integration: dcb52b0c83e8e85af4ab5d5c3ccf324906b6abcb on origin/refs/heads/master."}}]}
```

**Source:** [PR #845](https://github.com/terryyin/lizard/pull/845) at
`965ac261`. The contributor fixed the modified CCN defect of the December 15
review on December 19 and rebuilt the PR on the landed #800 reader on
December 22.

**Goal** — TypeScript users get the same metrics for a function whatever
types a generic call in a property value spells out. Syntax inside the call's
type arguments is not runtime code. It adds no decision, nesting or function
and ends no expression. The contributor gets #845 resolved.

**Scope** — Deliver after
the #800 story at `40f0eb6b922d2ba0a408cb3836e5abd459d70a94:.planning/seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments`, on the call type list its
reader confirms. The maintainer decided this order on December 21. #845 and #800
recognize the same lists in the same reader code, and one reader must own
them. #845 at `965ac261` does so: it extends the confirmation of #800.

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
- Land the PR's own commits by a merge, with corrections after it. The
  developer chose this on December 24 over the replacement planned before.
  Commenting on #845 needs authority.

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
