---
id: SEED-092
status: active
scope: one story
---

# SEED-092 — Use the Lizard process PR and process is…

<a id="ad-hoc-work"></a>

### Use the Lizard process PR and process is…

**Identity:** SEED-092#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft PR created or updated in the seven days ending
2026-12-17 22:47:29 UTC. Compare analyzer behavior and controls, check
dependencies, hosted checks and performance where affected, and link any
remaining corrections to their owners. Reuse SEED-091 for outstanding work.

**Issues** — [#856](https://github.com/terryyin/lizard/issues/856) should
serve the website and [#863](https://github.com/terryyin/lizard/issues/863)
should give equivalent Fortran spellings equal complexity and preserve both
procedures in all eight examples.

**Pull requests** — frozen against master `6a2d7fc4`.

- [#665](https://github.com/terryyin/lizard/pull/665) at `46b9f63de1fa` — Fix PHP method names after trait adaptations
- [#667](https://github.com/terryyin/lizard/pull/667) at `ea21f6283661` — Keep nested strings inside C# interpolation expressions
- [#671](https://github.com/terryyin/lizard/pull/671) at `73fd5b559527` — Keep C and C++ functions after global left shifts
- [#696](https://github.com/terryyin/lizard/pull/696) at `90e851ae34ff` — Count JS and TS ternaries that start a branch with super
- [#703](https://github.com/terryyin/lizard/pull/703) at `418dcbee6669` — Fix Rust function bodies after braced return types
- [#710](https://github.com/terryyin/lizard/pull/710) at `39bfffb5f4fb` — Count each PHP function parameter separately
- [#721](https://github.com/terryyin/lizard/pull/721) at `8bedf200a413` — Keep logical AND counts before nested assignments in C and C++
- [#728](https://github.com/terryyin/lizard/pull/728) at `65a629d5e809` — Skip PHP method declarations without bodies
- [#741](https://github.com/terryyin/lizard/pull/741) at `fde9aff88275` — Skip TypeScript overload signatures without a body
- [#743](https://github.com/terryyin/lizard/pull/743) at `d04105fdcdcc` — Distinguish JavaScript nested declarations from recursive calls
- [#745](https://github.com/terryyin/lizard/pull/745) at `12872e2d5760` — Count conditions in JavaScript and TypeScript template interpolations
- [#752](https://github.com/terryyin/lizard/pull/752) at `5e00fd4869a9` — Count PHP short-circuit word operators
- [#770](https://github.com/terryyin/lizard/pull/770) at `f0d65df4f49a` — End Kotlin expression bodies at the next statement
- [#781](https://github.com/terryyin/lizard/pull/781) at `12c81fa49100` — End Ruby nesting depth at statement and block boundaries
- [#800](https://github.com/terryyin/lizard/pull/800) at `9aaffa7a97f0` — Fix cognitive complexity around TypeScript call type arguments
- [#811](https://github.com/terryyin/lizard/pull/811) at `f32354f9a9b1` — Keep class field callbacks after a line break before an operator
- [#818](https://github.com/terryyin/lizard/pull/818) at `7773eebf2ac2` — Read awaited object methods in generic async arrows
- [#820](https://github.com/terryyin/lizard/pull/820) at `8ba1042a5ffc` — Keep Go if initializers inside the enclosing nesting level
- [#822](https://github.com/terryyin/lizard/pull/822) at `07cfa2447d2b` — Preserve nesting around condition blocks and lambda bodies
- [#823](https://github.com/terryyin/lizard/pull/823) at `10e118984dbb` — Preserve complete Scala names inside backticks
- [#826](https://github.com/terryyin/lizard/pull/826) at `0ae4221f5a5b` — Read the full Scala method signature before the body
- [#831](https://github.com/terryyin/lizard/pull/831) at `34bb529022aa` — Keep Kotlin nesting depth consistent across else branches
- [#838](https://github.com/terryyin/lizard/pull/838) at `215d4283fb3b` — Keep escaped TypeScript names inside type annotations
- [#841](https://github.com/terryyin/lizard/pull/841) at `3d1e8341bd9f` — Keep TypeScript generic arrow constraints out of the function list
- [#858](https://github.com/terryyin/lizard/pull/858) at `5ef71dfe5376` — Read Rust ranges, float literals and `*=`, `/=`, `%=` as one token each
- [#861](https://github.com/terryyin/lizard/pull/861) at `f0d14aac674a` — Count Rust `match` and `loop` as nested structures (-ENS)
- [#862](https://github.com/terryyin/lizard/pull/862) at `a188909c41f3` — build(deps-dev): bump vite from 8.3.5 to 8.4.4 in /website/frontend

## Decisions and proof

All 29 requests fit maintenance and bug fixing. They correct existing
metrics, procedure discovery, website availability or the website build
without changing public signatures. The review cut off at the timestamp
above. No comments, reviews or open threads appeared in the captured PRs.
Each head had successful applicable checks at capture. No issue comments
were present. No messages were posted and both issues remain open.

**Website** — #862 merged at `821e26f6` with the reviewed head and exact
predicted tree. The two manifests changed Vite and its resolved build
dependencies. Node 24 and npm 11.19 installed the lockfile, built production
assets, and passed 16 Cucumber scenarios (134 steps). The candidate passed
4,748 Python tests with 6 skipped and passed make. GitHub changes, Ubuntu
3.13, web and ci-proof passed. This build-only change does not modify the
analyzer or deploy the site. #856 remains a confirmed outage under
[SEED-093](SEED-093-website-availability.md#website-availability).

**Fortran** — #863 landed at `65799d44`. All eight published examples
failed on `6a2d7fc4` and matched both expected procedures after the repair.
The first three CCN pairs changed from 1/4, 2/3 and 2/4 to 4/4, 3/3 and
4/4. The first procedure now ends on lines 13, 4, 8, 8 and 7 in the five
boundary examples. Fixed-form comments with apostrophes, nonstrict,
identifier spelling, real BLOCK and both FORALL shapes have controls.
51 focused tests passed after independent refactoring. Full pytest and
make each passed 4,759 tests with 6 skips. The paired API comparison of
the issue fixtures plus fixed form was 21.9% faster (95% interval −27.4%
to −15.9%). Mixed CLI timing over 1,265 files was inconclusive (−1.4% to
+11.6% as load rose from 9.8 to 21.2). The CLI and shared analysis path
are unchanged. The affected Fortran API improved. No numeric threshold
was specified for the issue. The reporter's private corpus was unavailable.

**Parser PRs** — Each of the 26 proposed merges applied to the frozen
master, passed the tests in its affected test files and corrected the main
example through the analyzer. Also compared nearby controls including
following functions. The combined changes for #665, #667, #671, #696,
#703, #710, #721, #728, #741 and #831 passed 645 focused tests. A passing
example alone did not clear a PR for integration.

**Existing corrections** — [SEED-091](SEED-091-deferred-pr-corrections.md)
retains #770 (Kotlin continuation rules), #822 (duplicate branch tracking),
#752 (short tags still give 2 instead of 3), #800 (the class method named
`catch` disappears), #781 and #820 (Ruby and Go performance). Those six
heads are unchanged. #667 now counts null access consistently but fails
the deep interpolation control documented in its updated story.

**Existing performance work** — The same seed owns #743, #745, #811,
#818, #838, #841, #823, #826, #858 and #861. The JS/TS examples correctly
distinguished declarations from recursion, counted two template decisions,
kept callbacks and awaited methods, and skipped type-only code. The Scala
examples preserved the quoted name and two parameters. Rust token count
fell from 34 to 29 and nesting became 3 and 1. The local Rust API (#858)
and NS (#861) paired intervals were [−2.74%, +5.60%] and [−7.41%, +5.94%].
Neither clears the existing 3% upper bound. The host was still running
other suites. The assigned quiet-host work remains open.

**Merged reader fixes** — #671 preserved `table::capacity_mask` after a
global shift. #741 kept only the implemented TypeScript overload at CCN 2.
#665 kept the class name after a trait adaptation. #710 kept both PHP
parameters. #728 skipped the interface declaration and retained the next
function. The C++ API interval was [−1.98%, +2.44%] and JS/TS was
[−2.33%, +0.17%]. The combined PHP parameter run had short batches, so
the two-second repeat [−8.52%, +2.41%] supplied the result. The five
together passed the mixed 244-file CLI screen [−1.78%, +1.48%]. The three
PHP changes also passed 79 PHP tests together. On the final combined
candidate, 281 focused tests, 4,813 full tests (6 skipped) and make passed.
Checked applicable hosted jobs immediately before each guarded merge, then
verified each pair of parents and resulting tree. Master at `37c178c5`
matched the tested analyzer and tests. No separate acknowledgements sent.

**Further corrections** — #703 now handles braced returns and uses shared
attribute grouping, but the Rust parameter measurement found a slowdown.
Its [existing correction](SEED-091-deferred-pr-corrections.md#pr-703-rust-braced-return-types)
retains that evidence. [SEED-094](SEED-094-parser-review.md) covers #721
(incomplete handling of nested assignments), #696 and #831 (performance
unresolved). These PRs remain open.
