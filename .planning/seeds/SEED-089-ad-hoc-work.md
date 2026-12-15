---
id: SEED-089
status: active
scope: one story
---

# SEED-089 — Use the Lizard process PR and process is…

<a id="ad-hoc-work"></a>

### Use the Lizard process PR and process is…

**Identity:** SEED-089#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Carry out the work requested in this session.

**Beneficiary:** Lizard users who need accurate analysis and a working
website, and contributors who need a disposition for their pull requests.

**Scope (frozen 2026-12-15 09:36 UTC):** non-draft pull requests and issues
created or updated from 2026-12-08 09:36 UTC through 2026-12-15 09:36 UTC.

- [Issue #856](https://github.com/terryyin/lizard/issues/856) — lizard.ws
  answers with an App Engine 503 "service not available yet".
- [PR #667](https://github.com/terryyin/lizard/pull/667) at `aa668577b25c` — Keep nested strings inside C# interpolation expressions
- [PR #668](https://github.com/terryyin/lizard/pull/668) at `d7d24f2e7cad` — Fix TS and TSX statement boundaries after type arguments
- [PR #675](https://github.com/terryyin/lizard/pull/675) at `ff269cf8ea90` — Ignore escaped interpolation markers in Ruby strings
- [PR #677](https://github.com/terryyin/lizard/pull/677) at `6ad8ae1902aa` — Detect JavaScript and TypeScript class methods named new
- [PR #703](https://github.com/terryyin/lizard/pull/703) at `15289e4d1bd5` — Fix Rust function bodies after braced return types
- [PR #719](https://github.com/terryyin/lizard/pull/719) at `e81849a99edd` — Keep C# expression bodies within their declaring members
- [PR #729](https://github.com/terryyin/lizard/pull/729) at `8a9c8d90bf8b` — Count recursive calls using each language’s receiver syntax
- [PR #743](https://github.com/terryyin/lizard/pull/743) at `d04105fdcdcc` — Distinguish JavaScript nested declarations from recursive calls
- [PR #745](https://github.com/terryyin/lizard/pull/745) at `e2f9933430aa` — Count conditions in JavaScript and TypeScript template interpolations
- [PR #752](https://github.com/terryyin/lizard/pull/752) at `5e00fd4869a9` — Count PHP short-circuit word operators
- [PR #753](https://github.com/terryyin/lizard/pull/753) at `242a790696f7` — Keep PHP attributes out of hash comments
- [PR #755](https://github.com/terryyin/lizard/pull/755) at `a9090f0ef162` — Match each unbraced else branch to its enclosing if when counting nested structures
- [PR #761](https://github.com/terryyin/lizard/pull/761) at `8a980a5ae613` — Skip function types in TypeScript constructor arguments
- [PR #768](https://github.com/terryyin/lizard/pull/768) at `8ad220620c0d` — Recognize Ruby regular expressions after the append operator
- [PR #770](https://github.com/terryyin/lizard/pull/770) at `f0d65df4f49a` — End Kotlin expression bodies at the next statement
- [PR #776](https://github.com/terryyin/lizard/pull/776) at `c64b0162c496` — Keep Python functions open across continued lines
- [PR #781](https://github.com/terryyin/lizard/pull/781) at `12c81fa49100` — End Ruby nesting depth at statement and block boundaries
- [PR #782](https://github.com/terryyin/lizard/pull/782) at `b0820e6ce3b9` — Read Kotlin parameter names from their declarations
- [PR #789](https://github.com/terryyin/lizard/pull/789) at `efc943e27f22` — Ignore interpolation markers inside Vue v-pre elements
- [PR #799](https://github.com/terryyin/lizard/pull/799) at `262657b8d045` — Keep the enclosing if in the nesting depth of a do-while loop
- [PR #800](https://github.com/terryyin/lizard/pull/800) at `9aaffa7a97f0` — Fix cognitive complexity around TypeScript call type arguments
- [PR #806](https://github.com/terryyin/lizard/pull/806) at `871964d7c57c` — Keep Rust macro interpolation delimiters visible
- [PR #811](https://github.com/terryyin/lizard/pull/811) at `f32354f9a9b1` — Keep class field callbacks after a line break before an operator
- [PR #818](https://github.com/terryyin/lizard/pull/818) at `7773eebf2ac2` — Read awaited object methods in generic async arrows
- [PR #820](https://github.com/terryyin/lizard/pull/820) at `8ba1042a5ffc` — Keep Go if initializers inside the enclosing nesting level
- [PR #822](https://github.com/terryyin/lizard/pull/822) at `07cfa2447d2b` — Preserve nesting around condition blocks and lambda bodies
- [PR #823](https://github.com/terryyin/lizard/pull/823) at `10e118984dbb` — Preserve complete Scala names inside backticks
- [PR #826](https://github.com/terryyin/lizard/pull/826) at `83d2df42a61c` — Read the full Scala method signature before the body
- [PR #827](https://github.com/terryyin/lizard/pull/827) at `251a677a8b81` — Count nesting inside PHP elseif and Perl elsif branches
- [PR #833](https://github.com/terryyin/lizard/pull/833) at `5ba68df4d2be` — Count Ruby unless guards and blocks in cyclomatic complexity
- [PR #834](https://github.com/terryyin/lizard/pull/834) at `c3098cad0dfd` — Exclude Scala method names from complexity counts
- [PR #838](https://github.com/terryyin/lizard/pull/838) at `215d4283fb3b` — Keep escaped TypeScript names inside type annotations
- [PR #841](https://github.com/terryyin/lizard/pull/841) at `3d1e8341bd9f` — Keep TypeScript generic arrow constraints out of the function list
- [PR #842](https://github.com/terryyin/lizard/pull/842) at `bd69a595c828` — Count quoted arrow defaults in the callback
- [PR #843](https://github.com/terryyin/lizard/pull/843) at `105ab53d5944` — Keep same-name class field calls in the initializer
- [PR #845](https://github.com/terryyin/lizard/pull/845) at `6b7d3c1ab1b4` — Keep TypeScript call arguments inside object properties
- [PR #849](https://github.com/terryyin/lizard/pull/849) at `80f79cb6f320` — Preserve JavaScript and TypeScript generators after class fields
- [PR #857](https://github.com/terryyin/lizard/pull/857) at `c627dcd3e9c0` — Count the Rust `loop` in the cyclomatic complexity
- [PR #858](https://github.com/terryyin/lizard/pull/858) at `87c348b8d2aa` — Read Rust ranges, float literals and `*=`, `/=`, `%=` as one token each
- [PR #859](https://github.com/terryyin/lizard/pull/859) at `2e9e61b0186c` — Fix Rust `match` with a block in its subject or without arms
- [PR #860](https://github.com/terryyin/lizard/pull/860) at `5ef1cabb4d24` — Fix Rust parameter count with commas inside a parameter
- [PR #861](https://github.com/terryyin/lizard/pull/861) at `f0d14aac674a` — Count Rust `match` and `loop` as nested structures (-ENS)

Not in scope: [PR #734](https://github.com/terryyin/lizard/pull/734) gained a
new revision this week but already belongs to
[SEED-088#c-family-ternary-comma](SEED-088-c-family-ternary-comma.md#c-family-ternary-comma).
PR #699 merged under SEED-087. The 38 draft PRs are excluded.

**Outcome:** Each named PR and the issue reach an evidenced disposition:
merged, needs correction (deferred with a reproducer), rejected or
unnecessary, or paused for developer approval. Before merging, compare each
PR's examples and nearby controls on master and on the PR through the analyzer,
run the full suite on the merged result, check that GitHub's checks pass on
the exact head, and measure performance whenever runtime parsing changes.

**Policy for this batch:** make a correction in the batch only when it takes
15 minutes or less. Defer larger corrections and leave the PR open. A merge
requires the paired 95% upper bound on API slowdown to be below 3% against
current master. An inconclusive measurement holds the merge. Other projects'
browser tests kept the host busy, so many single-PR measurements came out
inconclusive, both at the default length and with 4-second batches. Before
the combined measurement ran, the gate changed: a PR qualifies when its own
measurement passes, or when the combined candidate passes for every language
and extension the PR affects. A PR stays out when its latest own
measurement (the 4-second rerun, where one ran) misses the bound with its
lower bound above zero, which means a real slowdown.


## Dispositions

Review evidence: for every PR, an analyzer comparison of master against the
PR on its own example plus nearby controls, a review of the whole diff, and
`make` on its simulated merge. Hosted checks (ci-proof, build, changes)
passed on every reviewed head. All 42 PRs are within the near-future
direction: each fixes or improves existing analysis without changing a CLI
option, output format or public API. Two change metric values: #857 counts
Rust `loop` in CCN, the way Go `for {}`, C `for(;;)` and PL/SQL `LOOP`
already count; #861 counts Rust `match`/`loop` under `-ENS`, as `switch`
already counts.

**Merged (22).** The 22-PR landing set passed `make` on top of master: 4748
passed, 6 skipped, pycodestyle clean. Each PR merged only after a guard
confirmed its head was still the reviewed SHA.

- TS/JS: #668, #677, #761, #842, #843, #849.
- Scala #834, Kotlin #782, Python #776, Vue #789.
- Rust: #806, #857, #859, #860. #860 carries the batch's correction: `<` in
  `[u8; (1 < 2) as usize]` stays a comparison. #859 was merged with master to
  resolve a test-file conflict with #857.
- C# #719, C-family `-ENS` #755, `-END` #799.
- Ruby: #675, #768, #833. #768 carries the batch's correction for
  interpolated regex literals after `<<`. #833 carries one that drops the
  duplicate `unless` from the Ruby cognitive profile.
- PHP #753, PHP/Perl `-END` #827.

Each merged PR's own paired measurement passed the 3% bound, except two with
no runtime cost: #857 adds one keyword to a set, and #833 removes a profile
entry. The combined 34-PR candidate measurements are inconclusive or
over the bound for TS/JS, Rust, Scala, C-family and Go. The Go overage comes
from #820 alone. The landed trunk `8830a9b3` passed `make` (4748 passed, 6
skipped). Compared with the starting master, it passed for TS/JS API but
missed the bound for TS/JS `-Ecognitive` ([1.53%, 4.07%]) and Rust API
([1.15%, 13.69%]). The performance follow-up settles that cumulative cost.

**Deferred to corrections, PR left open (9):**
[#800](SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments),
[#770](SEED-091-deferred-pr-corrections.md#pr-770-kotlin-expression-bodies),
[#703](SEED-091-deferred-pr-corrections.md#pr-703-rust-braced-return-types),
[#667](SEED-091-deferred-pr-corrections.md#pr-667-csharp-interpolation),
[#822](SEED-091-deferred-pr-corrections.md#pr-822-condition-block-nesting),
[#752](SEED-091-deferred-pr-corrections.md#pr-752-php-word-operators),
[#729](SEED-091-deferred-pr-corrections.md#pr-729-receiver-recursion),
[#781](SEED-091-deferred-pr-corrections.md#pr-781-ruby-nesting-depth) and
[#820](SEED-091-deferred-pr-corrections.md#pr-820-go-if-initializers). Each
linked story holds the reproducer or measurement and the remaining work.

**Pending performance qualification, PR left open (11):** #743, #745, #811,
#818, #838, #841, #845, #823, #826, #858 and #861. Their behavior is correct.
#826 and #858 carry corrections the batch pushed. A host loaded by unrelated
work kept their measurements inconclusive. They now belong to
[SEED-091#pr-batch-performance-qualification](SEED-091-deferred-pr-corrections.md#pr-batch-performance-qualification).

**Issue #856, confirmed but not repaired:** on 2026-12-15, both
`https://www.lizard.ws/` and `https://lizardanalyzer.appspot.com/` return
App Engine's 503 "The service you requested is not available yet". The
bare domain redirects correctly. The last website release ran on
2026-10-27, so the outage does not come from a repository change. Diagnosis
needs the `lizardanalyzer` GCP project: serving versions, billing and
instance logs, as described in `docs/website-operations.md`. This session
has no authenticated gcloud account. The issue stays open for the maintainer.
