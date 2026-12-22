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

<a id="pr-770-kotlin-expression-bodies"></a>

### End Kotlin expression bodies through the existing continuation pattern

**Identity:** SEED-091#pr-770-kotlin-expression-bodies
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/066-kotlin-expression-bodies/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"46a16a8b278afbc747c8d3882c113db123f1a675bef61d5caa17cf8e2baf955b","plan":"acd752ef9aea1e379c04cb6e748cd821bcb86f75992c2aad594cf8441d35fb1e"}}
```

**Source:** [PR #770](https://github.com/terryyin/lizard/pull/770), originally
reviewed at `f0d65df4` and revised at `7e84e582`.

**Goal** — Kotlin users can trust the range and complexity of a function
with an expression body. Its metrics include the entire expression and
leave the next statement or argument to its owner.

**Scope** — End functions, accessors and anonymous callbacks before the
next statement or enclosing delimiter reaches the counters. Keep nested
functions separate and preserve multiline control flow, operators, infix
calls, annotations and trailing lambdas. Treat `type` as a Kotlin name.
Keep the PR's tests, including nesting and cognitive complexity checks.

Use one Kotlin continuation decision following Scala's preprocessing
pattern. The revised PR already does this and drops the private Swift call.
Adapt it to the current parameter reader and keep the change small. General
Kotlin grammar, changes to other languages and new metric rules are out of
scope.

**Key examples**

- Analyze the PR's `Call` example. Report `receive` on line 2 and
  `tryReceive` on lines 6–10 with CCN 1 and 2 respectively. Keep `get`
  and `set` on lines 13 and 14.
- In a block, follow `fun score() = 1` with `if (ok) return` on the next
  line. Only the enclosing function gains a decision. In contrast, a new
  line starting with `.map` or `?:`, or following `0 until`, continues
  the expression.
- In `Pair(fun() = emptyMap<String, (Int) -> Int>(), if (flag) 1 else 0)`,
  the callback owns the complete map call. The second argument raises
  the caller's CCN to 2. The same decision stays with the caller after
  `fun(n: Int) = n < LIMIT`.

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

<a id="pr-729-receiver-recursion"></a>

### Detect recursion through each language's receiver syntax via the existing owner

**Identity:** SEED-091#pr-729-receiver-recursion
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/078-receiver-recursion/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"3db91da7f314cf3a38002df9a5f1a0851c70eab199aae4293d38395c9d37afc8","plan":"31b5ab6342e1225ac84c5fac0a7df5eb29ddc237f22edd0827b98d5e574da0ac"}}
```

**Source:** [PR #729](https://github.com/terryyin/lizard/pull/729) at
`9c4504f5` (rechecked December 21). The earlier review read `8a9c8d90`.

**Goal** — With `-Ecognitive`, users of PHP, Groovy, Kotlin and Lua get the
recursion point when a method calls itself on its own receiver, and no point
when it calls a same-named method on another object. The contributor gets
#729 resolved. The counter keeps one place that decides whether a call
reaches the current function.

**Scope** — Decide each call from the token before the member operator, in
the counter's existing receiver check. A call counts when that token names
the current object, and does not count when it names anything else.

- PHP: `$this` before `->` or `?->`.
- Groovy: `this` before `.` or `?.`. A spread call `*.` runs on the elements
  and never counts.
- Kotlin: `this`, `this?` and `this!!` before `.`.
- Lua: `self` before `:` or `.`, for `M.f = function(self)` and for
  `function M.f(self)`. The second form is named `M.f`, and a call matches
  its last part.
- Cyclomatic complexity, names, line ranges and other languages' cognitive
  results do not move.

The revised PR at `9c4504f5` gives these results and also `M.d` 1. It does
so with about 100 lines of grouped-receiver tracking in the shared counter,
a `precedes_operand` hook on two readers and receiver state set by the Lua
reader. On December 21 a five-line scratch change to the existing check gave
every result under Key examples and passed the 4,970 tests. It was not kept.

Not promised, because each needs the tracking this story leaves out:

- A receiver in parentheses, such as `($this)->run()`. Master gives 0 and
  that stays. The PR gives 1.
- A Lua call through the table name, such as `M:g()` inside
  `M.g = function(self)`. Master counts it only because it counts every
  `x:g()` there, so it drops to 0. The contributor found no such call in
  3,523 Lua files.
- Lua `M.h(self)` inside `function M.h(self)`, PHP `self::f()` and
  `static::f()`, and `function M:e()`, which the Lua reader names `M`.
  Master gives 0 for each.

Compare cognitive results with the PR on PHP, Groovy, Kotlin and Lua corpora
and explain every difference by the list above. The `api` workload with
`cognitive` and the `cli` workload each need a paired 95% upper slowdown
bound strictly below 3% by the
[paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md),
from 12 fresh launches on a quiet host.

Land as a replacement that credits the contributor. Closing #729 and
commenting need authority when execution starts.

**Key examples** — cognitive complexity per function.

```php
class RetryPlan {
    public function refresh($fallback) { $fallback?->refresh(null); }
    public function run(int $remaining): int {
        if ($remaining > 0) return $this->run($remaining - 1);
        return 0;
    }
}
```

- `refresh` has 0 and `run` has 2. Master gives 1 and 1.
- `function opt() { $this?->opt(); }` has 1.
  `function via($f) { getProvider($f)?->via(); }` has 0, where master gives 1.
- Groovy `def g(o) { o?.g() }` and `def h(l) { l*.h() }` have 0, where
  master gives 1 for each. `def k() { this?.k() }` keeps 1.
- Kotlin `fun i() { this?.i() }` and `fun l() { this!!.l() }` have 1, where
  master gives 0. `fun j(o: A?) { o?.j() }` keeps 0.
- Lua `M.b = function(self) self:b() end` keeps 1, and
  `function M.d(self) self:d() end` has 1, where master gives 0.
- Lua `function M.find(path) path:find() end` keeps 0.
  `M.f = function(self, o) o:f() end` has 0, where master gives 1.

<a id="pr-781-ruby-nesting-depth"></a>

### End Ruby nesting depth at statement and block boundaries without slowing Ruby analysis

**Identity:** SEED-091#pr-781-ruby-nesting-depth
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/079-ruby-nesting-depth/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"19ceee609f0803c5f943f0168985c4a4cc034db2313fced14b7c7b1859459e9f","plan":"06c38d37550ff3c97139ef81a7dd11fe36383b8fe5d05f731d8770515f18287c"}}
```

**Source:** [PR #781](https://github.com/terryyin/lizard/pull/781) at
`063039c0` (rechecked December 22). The earlier review read `12c81fa4`.

**Goal** — With `-END`, Ruby users get a nesting depth that ends where each
statement and block ends, so `-N` warns about real nesting and not about
sequential conditions. Ruby and Lua users who do not ask for nesting depth
pay nothing for it. The contributor gets #781 resolved.

**Scope** — The contributor revised the PR on December 18 to answer the
review's cost finding: the Ruby parser now picks its depth-tracking handler
when it changes state, and the default handler has no depth check. Qualify
that revision and merge it, with corrections where the review finds them.

- The Ruby reader measures depth from its own blocks. A level ends with its
  block, statement, parameter default or header. A modifier covers the
  expression before it.
- Only nesting depth moves. Function lists, line ranges, NLOC, CCN, token
  and parameter counts and nested structures stay identical, with and
  without `-END`. Lua results stay identical.
- The two commits after `12c81fa4` add 160 production lines and eight tests
  that configure the parser directly, one through the private `_Nesting`.
  They have had no review beyond the checks below. Review the whole change
  under [process a pull request](../../.agents/skills/lizard-process-pr/SKILL.md)
  before merging.
- Three `api` comparisons against master each need a paired 95% upper
  slowdown bound strictly below 3% by the
  [paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md),
  from 12 fresh launches on a quiet host: Ruby, Ruby with `nd`, and Lua,
  which shares the parser.

On December 22 the merge of `063039c0` into master `3098af7b` was clean and
passed 5,037 tests. On the frozen 97 Ruby and 33 Lua files, 16 Ruby
functions changed depth, each a correction, and nothing else changed in
four extension settings. Most of those Ruby files are test fixtures, so
compare again on real projects, such as the Rails and Jekyll files the
contributor timed, and sample the changes. One timing launch per Ruby
comparison on a busy host gave [-3.23%, 10.09%] and [-0.29%, 11.24%], which
decides nothing. The contributor's own single launches gave upper bounds of
1.33% or less.

Not promised:

- An `unless` or `until` block as a level. `unless ready … end` alone gives
  0 on master and stays 0.
- Lua nesting depth. Two sequential `if` blocks give 2 on master and stay 2.
- Parameter lists that end early at a call in a default. #760 owns that.

Land on the contributor's branch, which accepts maintainer pushes, or as a
replacement that credits the contributor. Merging or closing #781 and
commenting need authority when execution starts.

**Key examples** — nesting depth per function with `-END`.

```ruby
def render(ready, cached)
  if ready
    show_current
  end
  if cached
    show_saved
  end
end

def delay(seconds = busy? ? 30 : 10) = paused? ? 0 : seconds

def retry_limit(limit = if busy? then urgent? ? 1 : 2 else 3 end)
  limit
end
```

- `render` and `delay` have 1, where master gives 2. `retry_limit` keeps 2.
  `lizard -END -N1` on `render` alone reports no warning, where master
  reports one.
- Three modifier lines `return if a`, `log if b`, `mail unless c` give 1,
  where master gives 2.
- `jobs.each do |job| if job.ready? … end end` followed by
  `jobs.each { |job| job.skip if job.stale? }` gives 1, where master gives 2.
- `begin`, `read if cached?`, `rescue IOError`, `retry_later if online?`,
  `end`, then `report if verbose?` gives 1, where master gives 3.
- An `if`/`elsif`/`elsif` chain followed by a ternary gives 1, where master
  gives 2.
- `if` around `while` around `if` keeps 3.
- `(jobs.map do |job| job.render if job.active? end.compact) if ready` gives
  2: the modifier covers the block before it.

<a id="pr-820-go-if-initializers"></a>

### Keep Go `if` initializers at the enclosing nesting level without slowing Go analysis

**Identity:** SEED-091#pr-820-go-if-initializers
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/080-go-if-header-nesting/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"c4973479e746301a5c02f3b690ef2d6f1a451dd1e555e87230582e78bb292caa","plan":"44fe18199e63e411857aaabfc7d0ed688a118e111e5c96fcda4687d4817a7279"}}
```

**Source:** [PR #820](https://github.com/terryyin/lizard/pull/820), reviewed
at `8ba1042a` on December 15. The contributor revised it on December 18 to
`dc7e6542` to answer the review's performance finding.

**Goal** — Go users who run `-END` get a nesting depth that keeps an `if`
body one level inside its `if`, whatever the header holds before the body
brace. Go users who do not ask for nesting depth pay nothing for it. The
contributor gets #820 resolved.

**Scope** — The header of an `if` runs from the keyword to its body brace.
Nothing inside it closes the level the `if` opened or becomes its body:

- the semicolon after an initializer, as in `if n := len(q); n > 0`;
- the braces of a literal with an explicit type (`[]T{…}`, `[N]T{…}`,
  `map[K]V{…}`, `struct{…}{…}`), in the initializer or in the condition;
- braces inside parentheses or brackets, such as a literal passed to a call.
  A function literal there stays its own function with its own depth.

The level still ends with the body, so a following `if` is a sibling. A
`case` or `default` clause also ends at the closing brace of its `switch` or
`select`. On master the next statement inherits that clause's level. The
review accepted both corrections in #820.

#820 at `dc7e6542` is the reference for results. It merges cleanly into
master at `3098af7b`, and its 29 Go tests pass there. The correction may land
on that branch or as a replacement that credits the contributor. Slice
planning chooses, after reading the revision's design:

- The first version put the literal checks on every Go token. The revision
  moves them into `if` headers by letting the tokenizer read how far the
  reader has consumed, with a fallback for processors that read ahead.
- It adds a second reader hook to the nesting depth extension. Master
  already has `nesting_depth_tokens` for a reader that tracks its own
  statement boundaries.
- It changes the Go token pattern, which every Go analysis uses.

Qualify the result before resolving #820:

- On the Go standard library corpus, function lists, NLOC, CCN, token
  counts, NS and CogC are identical to master. Every nesting depth difference
  from #820 at `dc7e6542` is explained by the list below.
- By the
  [paired protocol](../../.agents/skills/lizard-process-pr/references/performance.md),
  the Go `api` workload and `api` with `nd` each have a 95% upper slowdown
  bound strictly below 3% against master, from 12 fresh launches on a quiet
  host. The review measured [0.75%, 4.93%] and [3.13%, 7.72%] at `8ba1042a`.
  For the revision the contributor reports −10.20% and [−7.96%, +0.48%] from
  one launch on 59 files. That is a screening result. It was not repeated
  during refinement, because the host load was 7.75.

Not promised. Master and #820 agree on each unless noted, and that result
may stay:

- A `for` header. `for i := 0; i < n; i++ { if y {…} }` and
  `for _, x := range []int{1, 2} { if y {…} }` report 1 for the same reason
  as the `if` initializer. #820 does not cover them. This is a separate
  correction that no story holds yet.
- A named literal inside an index in the condition, such as
  `if m[key{1, 2}] {`, which reports 1.
- Successive `case` clauses, which stack a level each, and a nested `if` in
  an `else if` body, which reports 1.
- A function literal whose `map` result type breaks the line before `[`.
  Master folds it into the enclosing function and #820 reports it
  separately. Keeping #820's result here changes the function list, so it
  must then be shown apart from the corpus comparison.
- #820's handling of custom tokenizers and of processors that read ahead.
  It serves that design and is needed only if the design is kept.

Closing #820 and commenting need authority when execution starts.

**Key examples** — nesting depth with `-END`.

```go
func send(queue []string, online bool) {
    if n := len(queue); n > 0 {
        if online { println(queue[0]) }
    }
}
```

- `send` has 2, where master gives 1. So does a function whose outer header
  is `if v, ok := m[k]; ok {`, `if cfg := []bool{a}; cfg[0] {`,
  `if []bool{a}[0] {` or `if err := run(Opts{A: 1}); err != nil {`.
- With `if err := do(func() { if y { println(1) } }); err != nil {` as the
  outer header, the enclosing function has 2 and `anonymous__0` keeps 1.
- Two `if v, ok := m[k]; ok { println(v) }` statements in a row give 1.
  `a := 1; b := 2` followed by `if y { if a > b {…} }` keeps 2.
- `switch x { case 1: println(x) }` followed by `if y { println(x) }` gives
  1, where master gives 2.
