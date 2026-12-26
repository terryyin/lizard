---
id: SEED-099
status: active
scope: one story
---

# SEED-099 — Use the process pr and process issue skills to process the new or updated issues and PRs in the past week that are open and not draft

<a id="ad-hoc-work"></a>

### Use the process pr and process issue skills to process the new or updated issues and PRs in the past week that are open and not draft

**Identity:** SEED-099#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft pull request that is new or updated in the past week.

**Beneficiary:** Lizard users who need accurate analysis, and contributors who
need a decision on their pull request or issue.

**Scope (frozen 2026-12-24 10:50 UTC, master `555eb46e`):** open issues and
non-draft pull requests created or updated since 2026-12-17.

- [Issue #869](https://github.com/terryyin/lizard/issues/869), fixed by PR #870
- [PR #657](https://github.com/terryyin/lizard/pull/657) at `9d87e0559072` — Fix Kotlin raw strings and quoted string templates
- [PR #702](https://github.com/terryyin/lizard/pull/702) at `79ec535a2269` — Count function exits independently across nested functions
- [PR #725](https://github.com/terryyin/lizard/pull/725) at `e226ddd3e545` — Keep keyword export aliases out of JavaScript and TypeScript complexity
- [PR #731](https://github.com/terryyin/lizard/pull/731) at `ab1b436bc954` — Keep Ruby modifier predicate blocks inside their methods
- [PR #746](https://github.com/terryyin/lizard/pull/746) at `d9d00cfcdcad` — Require a receiver for recursive PHP method calls
- [PR #756](https://github.com/terryyin/lizard/pull/756) at `29f0427d9e76` — Keep identifiers named def out of nesting depth
- [PR #772](https://github.com/terryyin/lizard/pull/772) at `8b23f78db003` — Measure Kotlin anonymous functions after a comma
- [PR #785](https://github.com/terryyin/lizard/pull/785) at `cfb967cf117e` — Exclude GNU label addresses from complexity
- [PR #792](https://github.com/terryyin/lizard/pull/792) at `6a4b7ec5290c` — Keep runtime functions after generic type aliases in TSX
- [PR #800](https://github.com/terryyin/lizard/pull/800) at `f6fc91aea37f` — Fix cognitive complexity around TypeScript call type arguments
- [PR #801](https://github.com/terryyin/lizard/pull/801) at `2ec590009e26` — Fix JavaScript nesting depth across else branches
- [PR #809](https://github.com/terryyin/lizard/pull/809) at `5e895c45aa22` — Fix nesting depth in Rust and Swift control conditions
- [PR #810](https://github.com/terryyin/lizard/pull/810) at `589b579e58c7` — Count the Kotlin when arm after an anonymous function
- [PR #814](https://github.com/terryyin/lizard/pull/814) at `55a33ca99545` — Count Python nesting at suite and expression boundaries
- [PR #817](https://github.com/terryyin/lizard/pull/817) at `2fa2395c71fd` — Fix cognitive complexity between JavaScript class fields
- [PR #835](https://github.com/terryyin/lizard/pull/835) at `9b6dd44d7b25` — Keep explicitly qualified Perl subroutine names
- [PR #836](https://github.com/terryyin/lizard/pull/836) at `69a70a3e57d8` — Keep Perl function ranges around anonymous prototypes
- [PR #846](https://github.com/terryyin/lizard/pull/846) at `63ca4b70d1b2` — Fix Go function boundaries for wire header array results
- [PR #851](https://github.com/terryyin/lizard/pull/851) at `8967e3e3cac4` — Preserve Perl package scopes and format value expressions
- [PR #870](https://github.com/terryyin/lizard/pull/870) at `faab9c6f8491` — Count array, pointer and reference parameters in C, C++ and Java
- [PR #871](https://github.com/terryyin/lizard/pull/871) at `1294265672a9` — Keep the previous statement out of R function names
- [PR #872](https://github.com/terryyin/lizard/pull/872) at `472c8a6dd2a3` — Report one-line GDScript functions

Not in this set, because another story owns them:
[#845](https://github.com/terryyin/lizard/pull/845) (SEED-091#pr-845-modified-ccn),
[#733](https://github.com/terryyin/lizard/pull/733) (SEED-091#pr-733-statement-breaks) and
[#774](https://github.com/terryyin/lizard/pull/774) (SEED-091#pr-774-optional-recursion).

**Outcome:** Each member is merged, corrected, deferred to a linked story with
a reproducer, unnecessary with evidence, or paused for developer approval.
Merging needs the PR's examples and nearby controls compared through the
analyzer, the full suite on the merged result, green hosted checks on the exact
head, and the 12-launch paired bound below 3% where runtime parsing changes.

**Result (2026-12-26):** 19 of the 22 pull requests are merged. The other three
are deferred to SEED-101#held-first-time-prs, on the developer's instruction to
close this story.

- **Merged unchanged at the heads above:** #746, #785, #731, #835, #836, #810,
  #772, #814, #725, #702, #801.
- **Merged after a correction on the contributor's branch:**
  - #756 `272c4132`: the `def` level applies only to Ruby and Scala, because
    #814 gives Python its own counter.
  - #851 `3507cc50`: with #836 it dropped every Perl sub that has a prototype.
  - #657 `e657b5f7`: uses the interpolation code that Scala already shares.
  - #792 `1c402763`, #817 `b0b569d6` and #800 `4be1c167`: moved onto the
    reader layout of #845.
  - #846 `1afc5fad`, #809 `cfc08d26`: conflicts resolved, and slow paths removed.
- **Deferred to SEED-101#held-first-time-prs:** #870, #871 and #872. GitHub
  holds the runs of first-time contributors, and the agent's token may not approve
  them. #870 needs no change and fixes issue #869. The corrections of #871
  (`a7ef9f70`) and #872 (`ec816814`) are on the contributors' branches.
- Master `af04bcda` has the product code and tests that were tested and timed.
- Master's hosted runs are green from `425707c8` on. The run of `ddaa7b82` failed
  once, in a timing test of the website smoke check on Windows and Python 3.8.
- No comment was posted, and no issue or pull request was closed by hand.

**Proof:** Each PR's examples and nearby controls were compared with master.
Full suite on Python 3.8 and the Nix Python, and `make`: 5655 passed and 6 skipped
with the 19, 5664 passed and 6 skipped with all 22. Hosted checks were green on
each merged head. Master and the set of 22 were compared on 19 languages, up to
400 files each and 900 for Go. Users will see these changes:

- Perl functions carry their full package name.
- Exit counts leave out the returns of nested functions, in ten languages.
- Python nesting depth agrees with an `ast` check for 4957 of 4972 functions;
  before #814 it was 3796.
- Rust and Swift nesting depth no longer changes with a block or closure in a
  condition.

**Coverage check:** one check of #801 found that no test noticed a leak of the
nested-`if` state out of a function value before `else`. A test for it is added.
The product code was correct.

**Performance:** 12 fresh launches of 20 pairs for each workload, limit 3%, with
all 22 PRs. R, Rust `nd` and Go missed the limit in their first round and were
measured again from the start after a correction. 34 launches with a competing load
and 7 with too-short batches were replaced.

| Workload | Change | 95% interval |
|---|---|---|
| C and C++, API with parameters | +0.12% | -0.65% to +0.90% |
| Java, API with parameters | +1.54% | +0.56% to +2.52% |
| Perl, API | +1.89% | +1.28% to +2.52% |
| Ruby, API | -0.12% | -0.83% to +0.59% |
| PHP, `cognitive` | +0.90% | -0.66% to +2.48% |
| Kotlin, API | +0.69% | -0.00% to +1.40% |
| Kotlin, `cognitive` | +0.65% | -0.18% to +1.49% |
| Scala, `ns` | +0.56% | -0.53% to +1.66% |
| Python, API | -2.33% | -3.23% to -1.42% |
| Python, `nd` | +0.97% | +0.35% to +1.59% |
| R, API (after correction) | +0.06% | -0.73% to +0.86% |
| Rust, `nd` (after correction) | +1.75% | +0.87% to +2.63% |
| Swift, `nd` (after correction) | -0.53% | -1.08% to +0.02% |
| Mixed, CLI | +0.88% | -0.10% to +1.87% |
| JS and TS, API | +1.06% | +0.38% to +1.74% |
| JS and TS, `cognitive` | +0.70% | -0.72% to +2.14% |
| JS and TS, `nd` | +1.61% | +0.72% to +2.50% |
| Go, API (after correction) | +0.09% | -0.33% to +0.51% |
| Go, `cognitive` (after correction) | -0.54% | -1.41% to +0.33% |

**Found on the way, not in this set:** a Go declaration without a body hides the
next function. For `func asm2()` followed by `func d(x int) int { ... }`, only
`asm2` is reported.
