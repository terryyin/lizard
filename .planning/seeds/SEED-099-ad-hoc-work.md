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
