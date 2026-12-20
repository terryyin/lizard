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

<a id="pr-703-rust-braced-return-types"></a>

### Find Rust function bodies after braced return types without a per-token filter

**Identity:** SEED-091#pr-703-rust-braced-return-types
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/067-rust-braced-return-types/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"78f507976ce8cefb35e5ef14be16129af667ac2b025e035dafd745f39bf3e60c","plan":"2119eb1b950a415315e8e507b8b4cf428201fc707e1e6a494bbc7478531a3b5b"}}
```

**Source:** [PR #703](https://github.com/terryyin/lizard/pull/703) at
`b0914b61` (rechecked December 19). The earlier deferral measured `418dcbee`.

**Goal** — Rust users get the whole function, with its decisions, when its
signature holds braces or an attribute. The contributor gets a decision on
the PR. Analyzing ordinary Rust stays as fast as before.

**Scope** — Keep const arguments, braced type macros and const bounds inside
the signature. A signature cut short inside a macro leaves the enclosing
and following functions intact. Read code that follows an attribute on the
same line, and keep documentation examples out of the metrics. The PR
contains all of this, so accept its head if it still qualifies and correct
it only for a confirmed defect.

Each Rust API workload and the mixed CLI needs a paired 95% upper slowdown
bound strictly below 3%. The PR's attribute grouping may replace the shared
token loop for files containing `#`, but may not add another pass over the
tokens. Out of scope are `Token![fn]` read as a declaration, a `>>=` that
closes generics (master also loses that function), and the sibling fixes for
[tuple fields](#pr-858-rust-tuple-fields) and
[local functions](#pr-861-rust-local-functions).

**Key examples**

- In the PR example, `fn header(cached: bool) -> Option<Tag<{ b'A' + 1 }>> {`
  with an `if`/`else` body spans lines 3–5 with CCN 2. Master reports
  line 3 only, with CCN 1.
- `-> Foo<{ N > 2 }> {`, `-> my_ty!{u8} {` and
  `where Assert<{3 > 2}>: IsTrue {` keep their bodies, and the next function
  is still reported.
- `-> Tag<{ #[allow(unused)] { 1 } }> {` on one line keeps its body and the
  next function.
- `#[inline] fn f(x: bool) { if x {} }` reports `f` with CCN 2. Master
  omits it.

<a id="pr-667-csharp-interpolation"></a>

### Count C# interpolation holes like other C# code

**Identity:** SEED-091#pr-667-csharp-interpolation
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/070-csharp-interpolation-holes/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"7914525c2aa5368030dd4efe356bbddca394fd2787f5c3f187b45a7ee3686e97","plan":"eb8bd7e5af96d9d1238ed923ba72f17040b7f5984d0edd78c1442f9f15d581f2"}}
```

**Source:** [PR #667](https://github.com/terryyin/lizard/pull/667) at
`566b1598` (rechecked December 20). The earlier review read `ea21f628`.

**Goal** — C# users can trust the report for code that uses interpolated
strings. A quote or brace inside a hole no longer hides the methods after it,
and a decision counts the same inside a hole as outside. The contributor
gets a decision on the PR. Analyzing C# stays about as fast as before.

**Scope** — Read regular, verbatim and raw interpolated strings, nested to
any depth. The code in their holes counts toward CCN, nesting, cognitive
complexity and tokens. Their text and format specifiers count toward none
of these. Function boundaries come from the surrounding code only. The
revised head contains all of this and replaced the recursive readers that
lost whole files, so accept it if its cost qualifies. Correct it only for a
confirmed defect.

Each C# API workload, with and without `-Ecognitive`, and the mixed CLI
needs a paired 95% upper slowdown bound strictly below 3%. That proof needs a
quiet host on AC power. Out of scope are better recovery from unterminated
strings, which read as on master, and new rules for what C# counts as a
decision.

**Key examples**

- In the PR example, `return $"{string.Join("\n{", values)}";` leaves `Join`
  at lines 3–6 and `Count` at line 8. Master reports only `Join`, at 3–9.
- `string H(Item i){ return $"{i?.Name}"; }` and
  `string M(Item i){ return i?.Name; }` both have CCN 2. Master gives `H` 1.
- `$"{(b ? "t" : "f")},{(c ? "t" : "f")}"` gives CCN 3 and cognitive
  complexity 2, as the same two conditionals do outside a string.
- `$"{count:00//00}"` and `$"{count:0?0}"` add no decision, and the next
  method is still reported.
- Return `('$"{' * 550) + 'x' + ('}"' * 550)`, generated in Python, from
  `string F()` and follow it with `int G(){return 1;}`. Both are reported.

<a id="pr-822-condition-block-nesting"></a>

### Keep nesting depth through condition blocks with one branch-directive owner

**Identity:** SEED-091#pr-822-condition-block-nesting
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/072-condition-block-nesting/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"55aac4cc59a5376c1ef8338855fbd31bb413feeea44a6e04346d54e9ea21cd08","plan":"fe1fa5a89b22e50ab0ef030354c8a66e6b66d56509051626591d08467aa66b9d"}}
```

**Source:** [PR #822](https://github.com/terryyin/lizard/pull/822) at
`9ff06b10` (rechecked December 20). The earlier review read `07cfa244`.

**Goal** — C, C++, Objective-C and Java users can trust the nesting depth
(ND) of a function whose condition holds a block. The `if` around a lambda
keeps its level, so deep code no longer slips under the limit. The
contributor gets a decision on the PR. Analysis stays about as fast as before.

**Scope** — With `-End`, a lambda, block, compound literal, initializer or
statement expression inside parentheses keeps the levels around it, and
statements inside it end as usual. Alternative `#if` branches that each open
the same condition count it once. One reader hook handles branch directives
for both ND and C# expression bodies. The revised head contains all of this,
so accept it if its cost qualifies. Correct it only for a confirmed defect.
Results without ND stay as on master.

The C-family, Java and C# ND API workloads, the plain C-family API and the
mixed CLI each need a paired 95% upper slowdown bound strictly below 3%. That
proof needs a quiet host on AC power. Out of scope are other languages' ND
(C# lambdas in conditions keep master's result) and a condition opened in two
separate `#ifdef` / `#ifndef` blocks, which master also miscounts.

**Key examples**

Save this as `allowed.cpp`.

```cpp
bool allowed(const int* first, const int* last, bool verified) {
    if (std::any_of(first, last, [](int score) { return score > 0; })) {
        if (verified) return true;
    }
    return false;
}
```

- `python lizard.py -End -N 1 -w allowed.cpp` warns with 2 ND and exits 1.
  Master reports 1 ND, stays silent and exits 0.
- A Java lambda, an Objective-C block, a C compound literal or a C statement
  expression in place of the lambda also gives 2. The next function stays at 0.
- With `#ifdef G`, `if (!(w & 1) ||`, `#else`, `if (`, `#endif`,
  `(h >> 8) % 31) { return 1; }`, two later `if` blocks at the same level
  leave the function at 1. Master gives 2. In zlib, `inflate` gives 6, as its
  first branches do alone. Master gives 11.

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

<a id="pr-743-recursion-cost"></a>

### Distinguish nested declarations from recursion within the cognitive API budget

**Identity:** SEED-091#pr-743-recursion-cost

JavaScript and TypeScript users need correct recursion scores on
[#743](https://github.com/terryyin/lizard/pull/743), head `d04105fd`.
For `class Task { run() { return { run() { return true } } } }` both
methods should score 0. Keep the score of 2 for a guarded recursive
`return { load: load(remaining - 1) }`.

Against `fd039b3f` the fix passed these examples, but 20 paired cognitive
API observations on the 88-file JS/TS corpus gave a 95% slowdown interval
of +1.59% to +3.63%. Mixed CLI passed (−0.85% to +0.99%). Investigate the
parenthesis check in `_Counter.process` (32,590 calls per corpus pass)
and the reader's declaration marker. Preserve genuine recursive calls.
Recheck both workloads on current master with upper bounds below 3%
before resolving the PR.

<a id="pr-745-template-owner"></a>

### Attribute template decisions to the arrow callback in JSX and TSX

**Identity:** SEED-091#pr-745-template-owner

For users of [#745](https://github.com/terryyin/lizard/pull/745)
at `12872e2d`, keep `status` at cognitive complexity 2 and CCN 3.
For both JSX and TSX analyze this function with
`-Ecognitive -Tcognitive_complexity=0 -w`.

```jsx
function outer(x) { return x.map(y => `${y ? 1 : 2}`); }
```

Warn on the callback alone. Its cognitive score should be 1 and
`outer` should score 0, just as when the template has parentheses.
The candidate reverses those scores. The atomic template scan
observes the condition before the reader establishes the callback.
Verify CCN attribution too, then qualify plain API, cognitive API
and mixed CLI against master before resolving the PR.

<a id="pr-811-escaped-members"></a>

### Keep escaped methods after class fields while preserving continued callbacks

**Identity:** SEED-091#pr-811-escaped-members

JavaScript and TypeScript users need both the line 6 callback in
[#811](https://github.com/terryyin/lizard/pull/811) at `f32354f9`
(parameter `value`, CCN 2) and a warning on line 3 with `-C1 -w` here.

```js
class C {
  a = 0
  \u0072ead(x) { if (x) return 1; return 0; }
  after(q) { return q; }
}
```

Node accepts the escaped name. On `1f85cc9d` the warning disappears
after applying the PR unless a semicolon or literal name is used.
Distinguish an escaped member from a leading operator in JS, JSX, TS
and TSX. Retain `after(q)`, then recheck plain API and mixed CLI cost.

<a id="pr-838-escaped-generic"></a>

### Keep functions with escaped generic return types in the TypeScript report

**Identity:** SEED-091#pr-838-escaped-generic

For TypeScript users, keep the original assertion example in
[#838](https://github.com/terryyin/lizard/pull/838) at `215d4283` through
line 5 with CCN 2, and accept a braced escape before type arguments.

```ts
type Value<T> = T;
function test(x: number): Valu\u{65}<number> {
  if (x) return x;
  return 0;
}
function after(q: number) { return q; }
```

TypeScript 6.0.3 accepts this. On `d154a6c3`, `test` ends too soon.
The candidate loses it in TS and spans the next function in TSX.
Match literal `Value<number>` in both variants. Report `test(x)` on
lines 2–5 with CCN 2 and `after(q)` on line 6 with CCN 1. Verify
plain API and mixed CLI performance on the corrected merge.

<a id="pr-845-modified-ccn"></a>

### Ignore type member names when counting modified CCN in generic calls

**Identity:** SEED-091#pr-845-modified-ccn

For users of [#845](https://github.com/terryyin/lizard/pull/845) at
`c0f98b2d`, preserve the cognitive correction for `label` (score 2,
nesting depth and nested structures 0) without changing modified CCN.

```ts
declare function lookup<K,V>(x:K,y:V):V;
function foo(x:any, y:string) {
  return { text: lookup<{ case: boolean }, string>(x, y) };
}
```

With `-m --csv`, expect 1 for `foo`, also when renaming `case` to
`switch`. On `ee02d541` the candidate changes 1 to 0 and 2 respectively.
Align modified CCN with the reader's type argument markers. Preserve
real switch behavior and check custom marked tokens across readers.
Qualify plain API, NS, ND and mixed CLI after the fix.

<a id="pr-729-receiver-recursion"></a>

### Detect recursion through each language's receiver syntax via the existing owner

**Identity:** SEED-091#pr-729-receiver-recursion

**Source:** [PR #729](https://github.com/terryyin/lizard/pull/729) at
`8a9c8d90`.

**Outcome:** with `-Ecognitive`, `$this->run()` recursion counts and
`$fallback?->refresh()` does not. Groovy `o?.g()` and `l*.h()` do not count,
and Kotlin `this?.i()` counts. Lua `self:b()` counts for both
`M.b = function(self) ... end` and `function M.d(self) ... end`. The PR gives
`M.d` 0.

**Remaining work:** the PR adds about 100 lines of grouped-receiver tracking,
language-named state on the shared context (`context.lua_member_assignments`)
and `precedes_operand` hooks. Try the existing owner first: add `$this` to
`_SELF_REFERENCES`, set `optional_chaining` for Groovy and Kotlin, and treat
Lua `:` with `self`. Also update the PR's
`test_php_grouped_receiver_after_word_operators` expectation if #752 lands.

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

<a id="pr-858-rust-tuple-fields"></a>

### Preserve Rust tuple fields across whitespace and comments

**Identity:** SEED-091#pr-858-rust-tuple-fields
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/069-rust-tuple-fields/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"eb52d93d993823633e7bfd0547bc2ffd424a345571819aa063d29108da089244","plan":"6d81708650dcbd7b5a432ca599b5357bd964943e3b06aa5fb4cc7853d9f7073a"}}
```

**Source:** [PR #858](https://github.com/terryyin/lizard/pull/858) at
`5ef71dfe` (rechecked December 19), deferred during
SEED-091#rust-pr-qualification.

**Goal** — Rust users get the PR's truer token counts for ranges, decimals
and compound assignments. The count of a chained tuple access stays the
same however it is formatted, so reformatting never drops a warning. The
contributor gets a decision on the PR.

**Scope** — A number after a member dot is a tuple index, wherever
whitespace, a newline or a comment falls around that dot. Everything else
in the PR keeps its result: ranges, decimals, `*=`, `/=` and `%=` are one
token each. Only token counts change. Functions, lines, parameters and CCN
stay as on master.

The plain Rust API and the mixed CLI each need a paired 95% upper slowdown
bound strictly below 3% against current master. That proof needs a quiet
host on AC power. Out of scope are `1.` and `1e3` as decimal tokens, the
shared symbol order in other languages, and the sibling fixes for
[braced return types](#pr-703-rust-braced-return-types) and
[local functions](#pr-861-rust-local-functions).

**Key examples**

- Save `pub fn spaced(t: ((u8,u8),)) -> u8 { t .0.1 }` as `fields.rs` and
  run `python lizard.py -w -T token_count=22 fields.rs`. It warns with 23
  tokens, as on master. The PR reports 21 and drops the warning.
- `t.0.1`, `t. 0.1`, `t /*...*/.0.1`, a newline before `.0.1` and a comment
  after the dot also give 23 and the warning.
- `1. / 0.5` keeps `0.5` as one token. Its dot ends a number and the
  division is not a comment.
- `0.5..1.5` is three tokens, and the PR's `scale` example has 29.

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
[braced return types](#pr-703-rust-braced-return-types) and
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
