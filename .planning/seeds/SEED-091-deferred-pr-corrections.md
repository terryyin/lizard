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

**Source:** [PR #770](https://github.com/terryyin/lizard/pull/770) at
`f0d65df4`.

**Outcome:** the reported example: `receive` spans lines 2–2 and
`tryReceive` spans 6–10. Expression bodies that use `when`, `try`, `if`/`else`,
`?:`, `.` and infix continuations end at the next statement. The change
reaches this through a line-continuation owner like Scala's
`preprocess` / `end_body_before_line` / `_continues_on`, not through a second
mechanism.

**Remaining work:** the PR's behavior passed about 45 probes without a
regression. Its design does not fit: `kotlin_states.py` grows from 267 to
601 lines, overrides the per-token `__call__`, adds lookahead scans and
naming heuristics, and accesses the protected `swift._next_significant`
(9× W0212). Rewrite it smaller, keeping the PR's tests. Estimate: 2–4 hours.

<a id="pr-703-rust-braced-return-types"></a>

### Find Rust function bodies after braced return types without a per-token filter

**Identity:** SEED-091#pr-703-rust-braced-return-types

**Source:** [PR #703](https://github.com/terryyin/lizard/pull/703) at
`418dcbee` (rechecked December 18).

**Outcome:** `header` in the PR example spans lines 3–5 with CCN 2.
`-> Foo<{ N > 2 }> {`, `-> my_ty!{u8} {` and `where Assert<{3 > 2}>: IsTrue`
keep their bodies. Ordinary Rust files gain no extra per-token pass.

**Remaining work** — The revised head uses shared hash grouping and passes
the signature, following function and attribute controls. Its parameter API
took 2.78% to 5.34% longer in a 20-pair comparison against `6a2d7fc4`
on the Rust examples and tests. A profile found 21,740 calls to
`_rust_tokens` in ten corpus passes. Isolate that cost and the signature
grouping cost, then verify ordinary Rust and attribute-heavy code with
both API workloads and the mixed CLI before merging.

<a id="pr-667-csharp-interpolation"></a>

### Count C# interpolation holes like other C# code

**Identity:** SEED-091#pr-667-csharp-interpolation

**Source:** [PR #667](https://github.com/terryyin/lizard/pull/667) at
`ea21f628` (rechecked December 18).

**Outcome:** the PR example reports `Join` at lines 3–6 and `Count` at
line 8. An expression has the same CCN inside an interpolation hole as
outside it. `string H(Item i){ return $"{i?.Name}"; }` and
`string M(Item i){ return i?.Name; }` both have CCN 2 on master's rule.

**Remaining work** — The revised head fixes the inconsistent question-mark
count. Its recursive literal and hole readers still lose the entire file on
deep nesting. Generate an expression in Python with
`('$"{' * 550) + 'x' + ('}"' * 550)`, return it from `string F()` inside a
class and follow it with `int G(){return 1;}`. Master reports F and G.
The PR reports a RecursionError and no functions. Use an iterative scan
and verify both methods along with the ordinary format and CCN controls.

<a id="pr-822-condition-block-nesting"></a>

### Keep nesting depth through condition blocks with one branch-directive owner

**Identity:** SEED-091#pr-822-condition-block-nesting

**Source:** [PR #822](https://github.com/terryyin/lizard/pull/822) at
`07cfa244`.

**Outcome:** with `-END`, a lambda, block, compound literal or statement
expression inside an `if`/`while` condition keeps the branch nesting (1→2 in
the PR's C++, Java and ObjC examples). Exactly one hook tracks `#if` branches,
shared with the C#-only tracker that
[PR #719](https://github.com/terryyin/lizard/pull/719) adds.

**Remaining work:** the PR's behavior is correct, and 8 corpus changes in
Java are all corrections. But the ND extension writes `reader.save_branch_depth`
and `context.has_expression_blocks` at runtime, and `CLikeReader.preprocess`
reads them back. It also adds a second `#if` tracker. Merge these into one
reader-owned branch-directive hook.

<a id="pr-752-php-word-operators"></a>

### Count PHP `and` / `or` with less tokenizer machinery

**Identity:** SEED-091#pr-752-php-word-operators

**Source:** [PR #752](https://github.com/terryyin/lizard/pull/752) at
`5e00fd48`.

**Outcome:** `return $ready and $reviewed;` has CCN 2, and `xor` is not
counted. Case-insensitive forms count; member, constant and named-argument
uses do not. In
`function shortTag($a, $b) { ?><? if ($a and $b) { echo 1; } ?><?php }`,
`shortTag` has CCN 3. The PR gives 2.

**Remaining work:** fix the short-tag case. Decide whether the roughly 100
lines of PHP tokenizer and preprocess handling should shrink toward adding
`'and', 'or'` to `_logical_operators`. That smaller change fails 8 of the
PR's edge tests. Coordinate with #753, which rewrites the same PHP
`generate_tokens` / `preprocess`.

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

<a id="pr-batch-performance-qualification"></a>

### Qualify seven JavaScript and TypeScript PRs on a quiet host

**Identity:** SEED-091#pr-batch-performance-qualification
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/062-js-ts-pr-qualification/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"be8ddb4125c886181e54fc9ce89df66f29b64192f739df933837c457f26bbfe4","plan":"f7f9710526cdaad1d97b1d1ad5a00f9c6ccf15454ef21deb257cf3c5411030e9"}}
```

**Goal** — Give seven contributors a decision on their parser fixes while
protecting JavaScript and TypeScript users from slower analysis.

**Source** — [SEED-089 review](https://github.com/terryyin/lizard/blob/4f81f42d/.planning/seeds/SEED-089-ad-hoc-work.md)
and the December 18 refresh. The reviewed heads and required TS/JS
workloads are listed below. #745 advanced from `e2f99334`. #845 advanced
from `6b7d3c1a` after review, so recheck its changed code.

| PR and December 18 head | API workloads |
| --- | --- |
| [#743](https://github.com/terryyin/lizard/pull/743) `d04105fd` | `-Ecognitive` |
| [#745](https://github.com/terryyin/lizard/pull/745) `12872e2d` | plain and `-Ecognitive` |
| [#811](https://github.com/terryyin/lizard/pull/811) `f32354f9`, [#818](https://github.com/terryyin/lizard/pull/818) `7773eebf`, [#838](https://github.com/terryyin/lizard/pull/838) `215d4283`, [#841](https://github.com/terryyin/lizard/pull/841) `3d1e8341` | plain for each |
| [#845](https://github.com/terryyin/lizard/pull/845) `c0f98b2d` | plain, `-ENS` and `-END` separately |

**Scope** — Compare each simulated merge with the master it would enter,
one PR at a time on a quiet host. Verify the example, nearby controls,
full checks and current hosted checks. Merge a qualified head or leave it
open with a reproducible reason and linked correction for a confirmed
problem. Each required workload must have a paired 95% upper slowdown
bound strictly below 3%. Contention, short batches or stale evidence
leave the decision pending. New submissions and unrelated fixes stay out.

**Key examples**

- For #743 a nested object method named `run` leaves its outer namesake at
  cognitive complexity 0. A recursive call still counts.
- If #745 passes plain API but cognitive has a valid upper bound of exactly
  3%, defer it. If a browser suite disrupted the run, repeat on a quiet
  host before drawing a conclusion.
- A passing #845 plain API cannot cover a missing nesting depth result.
  If master advances, verify the actual combination before merging.

**Batch boundaries** — The December 15 review found the expected behavior
and a passing `make` on all eleven simulated merges. The 34-PR simulation
also passed (4,770 tests). Single-PR intervals reached ±18% during unrelated
browser tests.
Combined TS/JS API [0.09%, 5.35%] and `-ENS` [2.87%, 9.88%], Scala and
Rust missed the bound. A combined rerun cannot identify which PR to admit.
Keep the original batch order, starting with the seven decisions sharing
the TS/JS corpus. The remaining Rust corrections are
[#858](#pr-858-rust-tuple-fields) and [#861](#pr-861-rust-local-functions).
Each group can finish independently.

<a id="scala-pr-qualification"></a>

### Qualify the Scala backtick and signature fixes together

**Identity:** SEED-091#scala-pr-qualification
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"planned","plan":"../slice-plans/063-scala-pr-qualification/PLAN.md","assessment":"not-ready","reasons":["Refine the Scala story and verify the combined backtick and signature controls before realigning the mapped slices."],"basis":{"document":"e04db27781fc26950a8c41d2f4681d682faf16664ae813691d8393db46e895f6","plan":"21652789a025332d01b322d8c2df56720ad4feb7b58792d7e0f49994addbd519"}}
```

**Goal** — Give Scala users accurate method names and parameters without
slower analysis. Resolve [#823](https://github.com/terryyin/lizard/pull/823) `10e11898` and
[#826](https://github.com/terryyin/lizard/pull/826) `0ae4221f` from SEED-089, including #826's tokenizer correction.

**Scope** — From the original SEED-091 performance batch. Compare each
simulated merge separately against current master on a quiet host with
Scala API and `api-parameters`. Require both paired 95% upper slowdown
bounds below 3%, correctness and current checks for merge. Document and
link a confirmed deferral. Retry inconclusive runs. If both land, keep
#823's backtick token rule in #826's rewritten `generate_tokens`.

**Example** — After both fixes the backtick name containing `#42` and the
following `timeout` survive. The separate `send` example has parameters
`message` and `options`, ends at line 5 with CCN 2 and retains `stop`.

<a id="rust-pr-qualification"></a>

### Qualify Rust token counts and nested structures on a quiet host

**Identity:** SEED-091#rust-pr-qualification
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"planned","plan":"../slice-plans/064-rust-pr-qualification/PLAN.md","assessment":"not-ready","reasons":["Refine the Rust story and verify the token and nested structure examples on current heads before realigning the mapped slices."],"basis":{"document":"db775d889eeb332d97320558828a4e1476f85a7bf365f4c0f90eb28a295d8a0f","plan":"bb0eb9ea5ff090c9cef559d1059fd793c9ce8eddddfc4121d9f6af66d3837be2"}}
```

**Goal** — Protect Rust analysis speed while resolving token counts in
[#858](https://github.com/terryyin/lizard/pull/858) `5ef71dfe` and nested structures in
[#861](https://github.com/terryyin/lizard/pull/861) `f0d14aac` from SEED-089.

**Scope** — From the original SEED-091 performance batch. Measure each
simulated merge separately against current master on a quiet host. Use
plain Rust API for #858 and Rust API with `-ENS` for #861. Require a paired
95% upper slowdown bound below 3%, correctness and current checks for
each merge. Document and link a confirmed deferral. Retry inconclusive runs.

**Example** — Keep #858's tuple-field correction after `?` and a block.
For #861, a labeled loop containing a `for` and an `if` gives 3 nested
structures. A match with simple arms gives 1.

<a id="merged-batch-performance"></a>

### Settle the cumulative cost of 22 PRs merged in the December 15 review

**Identity:** SEED-091#merged-batch-performance
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"planned","plan":"../slice-plans/065-merged-batch-performance/PLAN.md","assessment":"not-ready","reasons":["Refine the historical comparison and verify corpus reconstruction and attribution before realigning the conditional repair slices."],"basis":{"document":"a1a8a994d3d11579d31f556089941571e879c26fe0a41950dad6abb700f34348","plan":"cf308ffa5f682d6a1967473bca210c5518fb46ddcfb599bec4ec91c34b1a5f9a"}}
```

**Goal** — Determine whether the 22 PRs merged in SEED-089 collectively
slowed users' analysis and remove confirmed overhead at its source.

**Scope** — From the original SEED-091 performance batch. On a quiet host
compare `8830a9b3` with `426fee21` using the paired 95% upper slowdown
bound below 3%. The earlier TS/JS API control passed [−1.09%, 2.02%].
Resolve TS/JS `-Ecognitive` [1.53%, 4.07%], Rust API [1.15%, 13.69%] and
Ruby API [−1.28%, 3.55%]. Individual results cannot settle their sum.
Keep the historical comparison separate from later master and open PRs.

**Example** — If Rust confirms a cumulative slowdown, profile it, isolate
the responsible change, correct the owner where the cost remains and
remeasure with the same inputs. Preserve the merged analysis fixes.
A noisy interval alone cannot justify a parser edit.
