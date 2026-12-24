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

<a id="pr-774-optional-recursion"></a>

### Tell optional recursion from a call to a parameter of the same name in JavaScript

**Identity:** SEED-091#pr-774-optional-recursion
```json dough-story-dependencies
{"schemaVersion":1,"identity":"SEED-091#pr-774-optional-recursion","dependencies":[{"supplier":{"identity":"SEED-091#pr-845-modified-ccn","href":"seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn"},"implementation":"The #845 story's reorganization of the TypeScript reader on branch claude/keep-type-only-syntax-in-call-type-arguments-out: type aliases and type argument lists in their own modules, which brings typescript_declarations.py and typescript_preprocess.py under 250 lines.","rationale":"PR #774 edits typescript_declarations.py (265 lines on master) and typescript_preprocess.py (253). Both are over the file-size limit, so merging #774 first would oblige this story to reorganize them. The #845 story is Taken and has already reorganized both, with different seams. A second reorganization of the same files would conflict with it, and one of the two would be redone. At 36f99a89 the #845 branch and #774 conflict only in these two files.","condition":"Master contains the #845 story's result: typescript_declarations.py and typescript_preprocess.py are each at most 250 lines.","state":"waiting"}]}
```
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/083-optional-call-recursion/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"d62f759595110c105f83a7111b74ce7f9fb0faf1a38528076fc11800bc304cc5","plan":"6c205a49d76bdd321c33358944a122f03f620cc8dcb685d041aaefe70d9aeeb8"}}
```

**Source:** [PR #774](https://github.com/terryyin/lizard/pull/774). The
December 22 review under SEED-098 held it at `dbcb0430` for a second late
recursion list. Later that day the contributor merged master `dcb52b0c`, moved
optional calls into the list that decides bare calls, and fixed loop bindings
in braceless bodies and declarators after an expression arrow. The head is now
`b7af4392`.

**Goal** — JavaScript and TypeScript users get a cognitive recursion point
for `name?.()` only when the call reaches the function itself. Today no
optional call gets that point. The contributor gets #774 merged or replaced.

**Scope** — At `b7af4392` the list the review objected to is gone. Bare and
optional calls both wait in `possible_recursions`, and the counter asks each
candidate `calls(function)` once the reader knows the bindings. No review of
ours has read the commits after `dbcb0430`.

- Deliver the behavior of the head that is current when the story starts. If
  the head moved past `b7af4392`, review what changed first.
- Review the head's reader and counter changes against master before
  accepting it. The earlier review covered `dbcb0430` only.
- Qualify that head merged with current master by the
  [paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md),
  12 fresh launches each, on a quiet host. Every 95% upper bound must be
  below 3%: JavaScript and TypeScript through the API, each with `cognitive`
  and without it. The PR adds reader work at `function`, at declarators and
  at `?.`, and some of it runs without the extension.
- If the review finds a defect or a bound fails, correct it on the
  contributor's branch or in a replacement, and check again. Otherwise merge
  the PR as it is.
- The PR's new tests and the full suite pass on the merged result.

The contributor reports -0.68% (-1.65% to +0.31%) through the API and +0.07%
(-0.50% to +0.65%) with `cognitive`, for `b7af4392` against `dcb52b0c` on a
mixed corpus of 120 files. That is the contributor's measurement, not ours,
and it does not separate the two languages.

Scope limits:

- A bare call keeps master's answer and ignores a binding that hides the
  name. `function run({run, n}) { if (n) return run(n); }` stays at 2, while
  the same body with `run?.(n)` has 1.
- An arrow function gets no point for an optional call to its own name.
  `const run = (n) => run?.(n)` stays at 0, while `run(n)` there has 1.
- A local `class run {}` does not hide the name, so `run?.(n)` after it gets
  a point that master does not give. Calling a class throws, so the form is
  rare. The PR reports it for `switch` cases only; it happens in any block.
- `run?.<T>(n)` gets no point. Master gives the bare `run<T>(n)` none either.

On December 24, `b7af4392` merged into master `dc76a016` without conflict.
The full suite passed there, and the key examples gave the results below.

**Key examples**

- `function run(n) { if (n) return run?.(n); }` has cognitive complexity 2.
  Today it has 1.
- `function retry({retry: n}) { if (n) return retry?.({retry: n - 1}); }`
  has 2. The pattern binds `n`, so the call is recursive. Today it has 1.
- `function run({run, n}) { if (n) return run?.(n); }` keeps 1. The pattern
  binds `run`.
- `function run(n) { if (n) return run?.(n); let run = 1; }` keeps 1. The
  later `let` binds `run` for the whole block.
- In TypeScript, `using recover = lease; recover?.(id);` inside `recover`
  adds nothing.

<a id="go-nesting-depth-remainders"></a>

### Give Go `for` headers, `case` clauses and index literals their own nesting depth

**Identity:** SEED-091#go-nesting-depth-remainders
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/084-go-nesting-depth-remainders/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"cb4b9fd58bc465d828d8f8abcdf9443105feed90207bf3471531de2376204c09","plan":"65271ca5b70bf51c87905ecdfa4f39dea2a66aa131e836a1962e5c4c782c14cd"}}
```

**Source:** What SEED-091#pr-820-go-if-initializers left unpromised when it
landed [PR #820](https://github.com/terryyin/lizard/pull/820) on December
23, 2026, and what its review found. That story's section and plan are in
the history of this file and of `slice-plans/080-go-if-header-nesting/`.

**Goal** — Go users who run `-END` get a nesting depth that follows the
blocks of the function in `for` loops, `switch` and `select` clauses, headers
that index with a literal, and functions that use `def` or `try` as a name.
Today each of these reports a level too few or too many.

**Scope** — In Go only `if`, `for` and `case` open a level. Four corrections,
each observed on master at `dc76a016`:

- **`for` header.** The header runs from the keyword to its body brace, and
  the body is one level inside the `for`, whatever the header holds: the two
  semicolons of a three-part header, a literal with an explicit type, or
  braces inside parentheses or brackets. A function literal there stays its
  own function with its own depth. The level ends with the body. Today the
  first semicolon or literal brace ends the level, so the body reports a
  level too few. 6,227 functions of Go 1.23.4's standard library have a
  header with two semicolons, which makes this the largest remainder.
- **`case` clause.** The level of a `case` runs to the next `case` or
  `default` of the same `switch` or `select`, or to that statement's closing
  brace. Sibling clauses are at the same depth. Today a clause ends only at
  a closing brace, and at the first one. So successive clauses stack a
  level each, and a statement after a block or a literal in the same clause
  drops a level.
- **Brackets in a header.** A brace inside brackets after a name does not
  take the level of an `if` or `for` header: `m[key{1, 2}]` and
  `f[struct{}]()`. One function of that library has this form, `RecordedSum`
  in `cmd/go/internal/modfetch/fetch.go`. It should report 4 and reports 3.
- **Names.** `def`, `try`, `catch`, `while` and `foreach` are not Go
  keywords. As a variable or a label they open no level. Today each use
  opens one.

Qualify the result as SEED-091#pr-820-go-if-initializers did:

- On Go 1.23.4's standard library, function lists, NLOC, CCN, token counts,
  NS and CogC are identical to master. A sample of the nesting depth
  differences is read from the source, and each one is explained by the four
  corrections.
- Go `api` with and without `nd` stays below a 3% slowdown by the
  [paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md),
  from 12 fresh launches each. A reader hook that yields per token through
  `nesting_depth_tokens` cost 3.19% with `nd` for Go by itself, so that route
  needs another design. The timing needs a quiet host on AC power, with a
  load below 5, for 24 launches of about two minutes.

Not promised:

- A level for `default`. Its body stays at the depth of its `switch`, as in
  C and Java.
- A level for the block of a plain `else`. `if a {…} else { if y {…} }`
  keeps 1, as in C and Java.
- The same names in other languages. `int def = g(); return def + def;`
  gives 2 in C.
- The seed listed a nested `if` in an `else if` body reporting 1. It gives 2
  on master at `dc76a016`, with or without an initializer, so nothing is
  left to correct.

**Key examples** — nesting depth with `-END`. `{…}` stands for a block with
one call.

```go
func scan(n int, y bool) {
    for i := 0; i < n; i++ {
        if y { println(i) }
    }
}
```

- `scan` has 2, where master gives 1. So does a function whose outer header
  is `for _, x := range []int{1, 2} {` or
  `for i := m[key{1, 2}]; i < 3; i++ {`.
- With `for i := g(func() { if y {…} }); i < n; i++ {` as the outer header,
  the enclosing function has 2, where master gives 1, and `anonymous__0`
  keeps 1.
- `for i := 0; i < n; i++ {…}` followed by `if y { if y {…} }` keeps 2.

```go
func choose(x int, y bool) {
    switch x {
    case 1:
        println(x)
    case 2:
        if y { println(x) }
    }
}
```

- `choose` has 2, where master gives 3. A `select` with the same two
  clauses also has 2.
- Three `case` clauses that each hold one call give 1, where master gives 3.
- A single `case` that holds `if y {…}` and then `if y { if y {…} }` gives
  3, where master gives 2. One that holds `v := T{1}` and then `if y {…}`
  gives 2, where master gives 1.
- `default:` with `if y {…}` keeps 1. A `switch` with a `case` inside a
  `case`, the inner one holding `if y {…}`, keeps 3.

Headers and names:

- `if m[key{1, 2}] { if y {…} }` and `if x := f[struct{}](); x { if y {…} }`
  give 2, where master gives 1.
- `def := g()` followed by `return def + def` gives 0, where master gives 3.
  A label `def:` on `for { if y { break def } }` gives 2, where master
  gives 4.
