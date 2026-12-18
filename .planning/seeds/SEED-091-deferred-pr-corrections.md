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
the TS/JS corpus. The other four decisions belong to
[Scala](#scala-pr-qualification) and the Rust corrections for
[#858](#pr-858-rust-tuple-fields) and [#861](#pr-861-rust-local-functions).
[Already merged changes](#merged-batch-performance) have fixed historical
endpoints. Each group can finish independently.

<a id="scala-pr-qualification"></a>

### Qualify the Scala backtick and signature fixes together

**Identity:** SEED-091#scala-pr-qualification
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/063-scala-pr-qualification/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"f04166ed3c6f631c74f52e75e0807676d9242ceabb20d137e56bbfee2b65bfb4","plan":"65a88321dbc9e55ed3b90c9fc02ad8ba19e66f88b9f9a2b8894aa0807c8fcbff"}}
```

**Goal** — Give Scala users complete method names, correct parameters and
accurate CCN while protecting analysis speed. Give the contributor a
separate decision on each fix deferred from SEED-089.

**Scope** — Qualify [#823](https://github.com/terryyin/lizard/pull/823)
(`10e11898`) and [#826](https://github.com/terryyin/lizard/pull/826)
(`0ae4221f`, including its tokenizer correction). Compare each simulated
merge with the master it would enter. If both land, the second must
preserve both fixes. Other PRs and cumulative batch cost belong elsewhere.

Merge only with correct results, passing current checks and quiet-host
measurements where the paired 95% upper slowdown bound is strictly below
3% for each of Scala `api` and `api-parameters`. Retry inconclusive runs.
For a confirmed failure, leave that PR open with a reproducible reason
and a linked correction. Either decision can stand alone.

**Key examples**

- In #823's `Requests`, report `request#42 keeps the default status` on
  line 2 and `timeout` on line 3. Keep the spaces and hash in the name.
- In #826's `Mailbox`, the tuple default belongs to the second parameter
  list. Report `send` on lines 2–5 with CCN 2 and two parameters,
  `message` and `options`, followed by `stop` on line 6. A type projection
  such as `Bus#Event` must leave the rest of the line visible.
- With both fixes, give `send` the quoted name from `Requests`. Keep its
  complete name, parameters, range, CCN and the following `stop`.
- A valid 3% upper bound for parameter access blocks that PR even if plain
  analysis passes. A run disrupted by competing work leaves it pending.

<a id="merged-batch-performance"></a>

### Settle the cumulative cost of 22 PRs merged in the December 15 review

**Identity:** SEED-091#merged-batch-performance
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/065-merged-batch-performance/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"592426d9231ca527bc80120670040ec5b01a5b820e8682292daed234284c152e","plan":"18511c60c8c6f5731f4818e2ae630e27b72d193dd0f8344fcc2be25f065e4719"}}
```

**Goal** — Tell Lizard users whether the 22 PRs merged in SEED-089 made
analysis slower together, and remove any confirmed slowdown they still
have today without losing the fixes.

**Scope** — On a quiet host, compare the starting master `426fee21` with
the landed trunk `8830a9b3` on the December corpus. The paired 95% upper
slowdown bound must be strictly below 3%. Give a verdict for each workload
December left open:

| Workload | December interval |
| --- | --- |
| TS/JS API with `-Ecognitive` | [1.53%, 4.07%] |
| Rust API | [1.15%, 13.69%] |
| Ruby API | [−1.28%, 3.55%] |

Plain TS/JS API already passed at [−1.09%, 2.02%]. The two endpoints also
span the SEED-088 C-family work, which landed before the first merge at
`6207deb0`. A slowdown counts against the 22 PRs only when it also appears
from `6207deb0` to `8830a9b3`. Correct only a confirmed slowdown that
current master still has. Open PRs, SEED-088's own cost, other languages
and general tuning stay out.

**Key examples**

- Rust's upper bound is 2% on a quiet host: the December miss was noise.
  Record the verdict and leave the reader alone.
- Rust's interval is [4%, 6%] on a quiet host, and current master shows it
  too: profile it, correct the responsible code and remeasure on the same
  inputs. `HashMap<K, V>` still counts as one parameter.
- TS/JS cognitive misses from `426fee21` but passes from `6207deb0`: the
  22 PRs are cleared, and the rest is recorded as SEED-088's.
- Ruby's interval is [−1%, 4%]: this is inconclusive. It justifies no
  parser edit and leaves the verdict pending.

<a id="pr-858-rust-tuple-fields"></a>

### Preserve Rust tuple fields across whitespace and comments

**Identity:** SEED-091#pr-858-rust-tuple-fields
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** [PR #858](https://github.com/terryyin/lizard/pull/858) at
`5ef71dfe`, deferred during SEED-091#rust-pr-qualification.

**Outcome** — Rust users get the same token count and warnings when
formatting chained tuple accesses. For example, save this as `fields.rs`.

```rust
pub fn spaced(t: ((u8,u8),)) -> u8 { t .0.1 }
```

Run `python lizard.py -w -T token_count=22 fields.rs` under Nix.
Master `d0b4863f` reports 23 tokens and warns. The simulated merge reports
21 and drops the warning. Require 23 and a warning for each of `t.0.1`,
`t .0.1`, `t. 0.1`, `t /*...*/.0.1` and a newline before `.0.1`.

**Remaining work** — Keep the two indices separate in the Rust reader
when the decimal rule cannot see the operand immediately before the dot.
Cover the variants above and preserve true decimals, ranges, assignments
and the 29-token `scale`. Recheck consumers, then qualify the corrected
head against current master on a quiet host with the plain Rust API
(paired 95% upper slowdown bound below 3%) and mixed CLI. Require full
local and applicable hosted checks before merge.

<a id="pr-861-rust-local-functions"></a>

### Keep enclosing Rust loops and matches out of local function metrics

**Identity:** SEED-091#pr-861-rust-local-functions
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Source:** [PR #861](https://github.com/terryyin/lizard/pull/861) at
`f0d14aac`, deferred during SEED-091#rust-pr-qualification.

**Outcome** — Rust users see only a function's own control structures in
its NS metric. Save the following as `local.rs`.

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

Run `python lizard.py -ENS --NS 1 -w local.rs` under Nix. Master
`d0b4863f` gives NS 1 for `inner` but misses the loop in `outer`.
The simulated merge counts the loop in both functions, so `inner` scores
2 and triggers a false warning. Expect 1 for each function and no warning.
Moving the declaration above the loop or into a match arm must leave
`inner` at 1.

**Remaining work** — Isolate the NS stack for local Rust functions and
restore the enclosing function's structures on return. Rust reports
`top_nesting_level` 0 for both functions here. Test these cases, the
contributor's four examples, following files and non-NS metrics.
Requalify against current master with the Rust NS API on a quiet host
(paired 95% upper slowdown bound below 3%), mixed CLI, full local and
applicable hosted checks before merge.
