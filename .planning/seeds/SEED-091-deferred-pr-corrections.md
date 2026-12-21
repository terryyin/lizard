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

<a id="pr-752-php-word-operators"></a>

### Count PHP `and` / `or` with less tokenizer machinery

**Identity:** SEED-091#pr-752-php-word-operators
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/073-php-word-operators/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"d94ddf8fab221d63444096eeae1564a26de25ea8c69549f3e1ca4ecca4425b65","plan":"04a5a48b6026a05d4e28c9657779bbcfac79ebbcd83d70287c56211c47520808"}}
```

**Source:** [PR #752](https://github.com/terryyin/lizard/pull/752) at
`d5b9152c` (rechecked December 20). The earlier review read `5e00fd48`.

**Goal** — PHP users get the same complexity whether a condition is written
with `and` / `or` or with `&&` / `||`. The contributor gets a decision on the
PR. The reader stays small enough to maintain.

**Scope** — Count `and` and `or`, in any letter case, wherever they join two
operands. Leave `xor` uncounted, because it always reads both sides. Names
add nothing: methods, constants, enum cases, named arguments and parts of a
qualified name such as `Or\Rules`.

Recognize the words in the reader's existing keyword pass and leave the
tokenizer as it is on master. The revised PR fixes the short tag, but grows
the 109-line reader by 78 lines. On 213,000 functions from ten PHP projects,
the keyword pass alone gives exactly the PR's results.

The PR's extra code serves five constructed tests, and these are out of
scope. Three are words inside an interpolated key, a shell command or an XML
instruction. Master already counts `&&` there, and the PR leaves that as it
is. The others are `1and $x` without a space, and a Unicode name with a
combining accent before `OR`. Faster PHP tokenizing, which the PR also
brings, would be a separate change.

The PHP API and the mixed CLI each need a paired 95% upper slowdown bound
strictly below 3%. That proof needs a quiet host on AC power.

**Key examples**

- `return $ready and $reviewed;` has CCN 2 and cognitive complexity 1. Master
  gives 1 and 0.
- `return $a AND $b Or $c;` has CCN 3. `return $a xor $b;` has CCN 1.
- `$rule->or($x)`, `Rule::AND`, `const OR = 2;`, `case Or;` and `h(and: $x)`
  add no decision, but `$rule->function or $x` adds one.
- `return Or\Rules::matches($job) and \is_readable($path);` has CCN 2.
- In `function shortTag($a, $b) { ?><? if ($a and $b) { echo 1; } ?><?php }`,
  `shortTag` has CCN 3.

<a id="pr-745-template-owner"></a>

### Attribute template decisions to the arrow callback in JSX and TSX

**Identity:** SEED-091#pr-745-template-owner
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/075-template-decisions/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"e956e11fb3eb22d0842bf6caa32edbfda3c5acbf31c2cca2b576323fc4982938","plan":"7bb367fff452758ef83c7a3e140efc6678f70fa453000caf1133a9ed6c884ce8"}}
```

**Source:** [PR #745](https://github.com/terryyin/lizard/pull/745) at
`c6ce7380` (rechecked December 21). The earlier review read `12872e2d`, which
still gave the callback's decision to `outer`.

**Goal** — JavaScript and TypeScript users can trust the cognitive complexity
of a function that builds text with template literals. A condition inside `${}`
counts, and it counts for the function it belongs to. In JSX and TSX the same
holds for CCN. The contributor gets a decision on the PR.

**Scope** — Count ternaries and logical operators inside `${}` at their nesting
level, in JS, JSX, TS, TSX, Vue and Svelte. When an arrow callback's body starts
with a template, that callback owns the template's decisions. Conditional types
inside a template literal type add nothing. The revised PR does all of this, so
accept it if its cost qualifies. Correct it only for a confirmed defect. CCN
changes only for such callbacks in JSX and TSX, and no other metric changes.

The plain API, the cognitive API and the mixed CLI each need a paired 95% upper
slowdown bound strictly below 3%. That proof needs a quiet host on AC power.

Out of scope is a template whose text spans lines inside an unbraced `if` or a
ternary branch. The line break ends that structure too early, so a decision
after it scores one level low. Master scores it lower still. Custom TSX readers
that override `process_token` are also out. None ship with Lizard.

**Key examples**

Save this as `callback.jsx` and as `callback.tsx`.

```jsx
function outer(x) { return x.map(y => `${y ? 1 : 2}`); }
```

- `python lizard.py -Ecognitive -Tcognitive_complexity=0 -w callback.jsx` warns
  about the callback alone and exits 1. The callback has cognitive complexity 1
  and CCN 2, and `outer` has 0 and 1. Parentheses around the template change
  nothing. Master is silent, and gives the callback CCN 1 and `outer` CCN 2.
- The PR's `status`, with one ternary and one `&&` in a template, has cognitive
  complexity 2 and CCN 3. Master gives 0 and 3.
- In ``x.map(y => y ? `${y ? 1 : 2}` : 3)`` the callback has cognitive complexity
  3, because the second ternary is nested. Master gives 1.

<a id="pr-811-escaped-members"></a>

### Keep escaped methods after class fields while preserving continued callbacks

**Identity:** SEED-091#pr-811-escaped-members
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/074-escaped-class-members/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"8f6ca67c5466c215bb08656079495725f2c9d491f180f020734e05d61ef6cf2b","plan":"05de0a7c845d796963f70543a08c0d735c5e37428e7b84b19a94e2d1eacd3ef0"}}
```

**Source:** [PR #811](https://github.com/terryyin/lizard/pull/811), originally
reviewed at `f32354f9` and revised at `5379d5fe`.

**Goal** — JavaScript and TypeScript users see the callbacks in a class
field that continues on the next line. They still see the method after a
field without a semicolon when its name starts with a Unicode escape.

**Scope** — A class field without a semicolon ends at the next line unless
that line starts with a token that continues an expression, such as `+`,
`||` or `?`. A backslash starts a new member. This holds in JS, JSX, TS and
TSX. The contributor's revision already does this, so the work is to
qualify the revised head against current master and decide the PR. Confirm
that paired plain API and mixed CLI slowdown stays below 3%. The reported
name of an escaped method stays as master gives it, `u0072ead` here. After
a field without a semicolon, a next line starting with `*` or `in` is no
longer read as a method. Node rejects that source, so no result is promised
for it.

**Key examples**

- Analyze this class as `.js`, `.jsx`, `.ts` and `.tsx`. Report line 3 with
  parameter `x` and CCN 2, and `after(q)` on line 4 with CCN 1. With
  `-C1 -w`, the CLI warns about line 3. The first revision lost line 3.

  ```js
  class C {
    a = 0
    \u0072ead(x) { if (x) return 1; return 0; }
    after(q) { return q; }
  }
  ```

- Replace line 2 with `a = (v) => v || 1`. Report `a` on line 2 alone with
  CCN 2, then the same two methods. Master reports `a` on lines 2–3 with
  CCN 3 and no escaped method.
- In the PR's `Chart` class, `series = 1` continues with
  `+ Number(new (Metric)<number>(value => value || 2).normalize(0));` on
  line 6. Report that callback with parameter `value` and CCN 2, and `read`
  on line 7. Master reports no callback.
- A field `handler = this.onClick` continues on line 3 with
  `|| (event => event && event.preventDefault())`. Report the callback on
  line 3 with CCN 2 and the next method on line 4.

<a id="pr-838-escaped-generic"></a>

### Keep functions with escaped generic return types in the TypeScript report

**Identity:** SEED-091#pr-838-escaped-generic
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/076-escaped-generic-return-types/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"e0c187b8b188606974e00070cd43a27ceae1c86713c538e72576e3b3267c8a2d","plan":"e83b2f2b7279b01e31dff303f2786c721183be16630d06fc3069a58ed6a3a5ab"}}
```

**Source:** [PR #838](https://github.com/terryyin/lizard/pull/838), originally
reviewed at `215d4283` and revised at `1a2e0cb9`.

**Goal** — TypeScript users see the whole function, and the function after
it, when a type name in its signature contains a braced Unicode escape such
as `Valu\u{65}`.

**Scope** — Read a braced escape as part of the name it sits in, so its
braces neither open a function body nor a TSX tag. Type arguments after the
name work as they do after `Value`. This holds in TS and TSX for return
types, assertion subjects, parameter types and type parameters. The
contributor's revision already does this, so the work is to qualify the
revised head against current master and decide the PR. Confirm that paired
plain API and mixed CLI slowdown stays below 3%. The tokenizer is shared with
JavaScript and JSX, so there too a braced escape now counts as two tokens
instead of five. The reported name of an escaped function or parameter stays
as master gives it, such as `st` for `t\u{65}st`.

**Key examples**

- Analyze this as `.ts` and `.tsx`. Report `test(x)` on lines 2–5 with CCN 2
  and `after(q)` on line 6 with CCN 1, as for a literal `Value<number>`.
  TypeScript 6.0.3 accepts the source. Master ends `test` on line 2 with
  CCN 1, and in TSX it also loses `after`. The first revision lost `test` in
  TS and spanned the next function in TSX.

  ```ts
  type Value<T> = T;
  function test(x: number): Valu\u{65}<number> {
    if (x) return x;
    return 0;
  }
  function after(q: number) { return q; }
  ```

- In the PR's `Validator` class, `check(value: unknown): asserts \u{76}alue`
  continues with `is string {` on the next line. Report `check` on lines 2–5
  with CCN 2 and the next method on line 6. Master ends `check` on line 2
  with CCN 1.
- A class property `count: number` without a semicolon is followed by
  `\u{61}dd(n: number) { if (n > 0) this.count += n; }`. Report that method
  on line 3 with CCN 2 and the constructor on line 4, as master does.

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

**Source:** [PR #781](https://github.com/terryyin/lizard/pull/781) at
`12c81fa4`.

**Outcome:** with `-END`, `render` and `delay` in the PR example have
nesting depth 1, and `retry_limit` keeps 2. Sequential `if`s, modifiers,
blocks containing `if`, and `begin`/`rescue` no longer stack, while nested
`if`/`while`/`if` still reports 3. Paired API measurements on Ruby, with and
without `-END`, have a 95% upper slowdown bound below 3%.

**Remaining work:** the behavior is correct across the reviewed controls. The
PR's 4-second paired runs against master showed Ruby API slowdowns of
[1.37%, 3.35%] by default and [3.79%, 5.07%] with `-END`. The cost comes from
a `self.nesting` check on every token in `_state_global` for Ruby and Lua,
even without `-END`, plus the reader-owned `_Nesting` counter. Make the
counter cost nothing when nesting depth is off, then measure again.

<a id="pr-820-go-if-initializers"></a>

### Keep Go `if` initializers at the enclosing nesting level without slowing Go analysis

**Identity:** SEED-091#pr-820-go-if-initializers

**Source:** [PR #820](https://github.com/terryyin/lizard/pull/820) at
`8ba1042a`.

**Outcome:** with `-END`, `if n := len(q); n > 0 { if … }` has nesting depth
2 (master gives 1), and so do `if v, ok := m[k]; ok`, slice literals and
struct literals in the initializer. Function lists, NLOC, CCN, tokens, NS and
CogC stay identical on the Go standard library corpus. Paired Go API
measurements, with and without `-END`, have a 95% upper slowdown bound below
3%.

**Remaining work:** the review sampled 276 ND changes in the Go standard
library, and all were corrections. #820 is the only accepted change that
affects Go. The combined 4-second paired runs against master gave
[0.75%, 4.93%] for the API and [3.13%, 7.72%] with `-END`. The PR adds
whitespace and comment checks, `_LOOKAHEAD_TOKENS` membership, a
literal-brace lookup and `last_token` tracking to every Go token. Move that
work out of the per-token path, then measure again.

<a id="pr-861-rust-local-functions"></a>

### Keep enclosing Rust loops and matches out of local function metrics

**Identity:** SEED-091#pr-861-rust-local-functions
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/071-rust-local-functions/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"03e8e2e8e2f524a5541c51fdbeffb64d0796ad743d82bd3e63d80d5335fe0564","plan":"7125b8f74ea3d7b658fe9075b4d8912e11ea5663f14af453ffd4b7486a8d07d5"}}
```

**Source:** [PR #861](https://github.com/terryyin/lizard/pull/861) at
`f0d14aac`, deferred during SEED-091#rust-pr-qualification.

**Goal** — Rust users can set a limit on nested control structures (NS)
without a local function triggering a warning for an enclosing loop or match.
The enclosing function still counts its own structures.

**Scope** — Count Rust `loop` and `match` alongside `if`, `else`, `for` and
`while`. Count structures separately for each function. Resume the enclosing
function's count when a local function ends. Keep subsequent files independent
and preserve function boundaries and non-NS metrics. Changes to other languages,
[braced return types](https://github.com/terryyin/lizard/pull/703) and
[tuple fields](#pr-858-rust-tuple-fields) are outside this correction.

Before resolving #861, qualify the correction against current master on a
quiet host. Require a paired 95% upper slowdown bound below 3% for the Rust
NS API, check the mixed CLI, and pass full local and applicable hosted checks
before merge.

**Key examples**

Save this as `local.rs`.

```rust
pub fn outer() {
    loop {
        fn inner(x: bool) { if x {} }
        inner(true);
        break;
    }
}
pub fn next(x: bool) { if x {} }
```

- Run `nix develop -c python lizard.py -ENS --NS 1 -w local.rs`.
  Expect NS 1 for each function, no warning and exit 0. Master `f43ffb89`
  misses the loop in `outer`. The PR merged locally with that revision
  gives `inner` NS 2 and exits 1.
- Move the declaration above the loop or replace the loop with
  `match true { _ => { fn inner(x: bool) { if x {} } inner(true); } }`.
  All three scores stay at 1.
- In the original loop, replace the call with `if true { inner(true); }`.
  Only `outer` reaches 2 and warns. The loop remains active after `inner`.
- In the contributor's examples, a match with several arms scores 1,
  a labelled loop containing a `for` and an `if` scores 3, an `if` in a
  match arm scores 2, and a call to `with` scores 0.
