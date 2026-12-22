---
id: SEED-098
status: active
scope: one story
---

# SEED-098 — Use the process PR and process issues skills to process the open PR or issues that are new or updated and is not dropped from the past.

<a id="ad-hoc-work"></a>

### Use the process PR and process issues skills to process the open PR or issues that are new or updated and is not dropped from the past.

**Identity:** SEED-098#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft pull request that is new or updated since the last
batch closed its window, without reopening what an earlier review declined.

**Beneficiary:** Lizard users who need accurate analysis, and contributors who
need a decision on their pull request or issue.

**Scope (frozen 2026-12-22 10:10 UTC, master `e7c1ae10`):** issues and
non-draft pull requests created or updated since 2026-12-17 22:47 UTC, where
the SEED-092 batch stopped.

- [Issue #693](https://github.com/terryyin/lizard/issues/693) and
  [issue #863](https://github.com/terryyin/lizard/issues/863)
- [PR #669](https://github.com/terryyin/lizard/pull/669) at `0f33e564f5d5` — Measure Lua nesting from control blocks
- [PR #697](https://github.com/terryyin/lizard/pull/697) at `6a49c235799b` — Fix Rust function ranges after quote interpolation
- [PR #705](https://github.com/terryyin/lizard/pull/705) at `3ce9585745ba` — Keep parameter names when default values span multiple lines
- [PR #712](https://github.com/terryyin/lizard/pull/712) at `9e6dcf864c11` — Keep logical sequences together across Scala and Rust question marks
- [PR #721](https://github.com/terryyin/lizard/pull/721) at `c77f8c5c0851` — Keep logical AND counts before nested assignments in C and C++
- [PR #732](https://github.com/terryyin/lizard/pull/732) at `60afc3805fba` — Keep JavaScript object literals and logical sequences in the correct expression
- [PR #733](https://github.com/terryyin/lizard/pull/733) at `d7562889229b` — End logical sequences at statement breaks in Kotlin, Swift and Scala
- [PR #750](https://github.com/terryyin/lizard/pull/750) at `0e56d690de1b` — Count Scala code inside string interpolation
- [PR #754](https://github.com/terryyin/lizard/pull/754) at `6cc5ecbf25b3` — Count the nesting depth of completed else-if branches
- [PR #759](https://github.com/terryyin/lizard/pull/759) at `a4275f81ee34` — Fix Dart complexity for nullable generic declarations
- [PR #763](https://github.com/terryyin/lizard/pull/763) at `58b934541c70` — Keep Perl decisions after defined-or operators
- [PR #770](https://github.com/terryyin/lizard/pull/770) at `7e84e582790f` — End Kotlin expression bodies at the next statement
- [PR #774](https://github.com/terryyin/lizard/pull/774) at `dbcb04308adc` — Fix optional recursion with destructured JavaScript parameters
- [PR #790](https://github.com/terryyin/lizard/pull/790) at `2478758178ae` — Keep runtime functions after TypeScript type aliases
- [PR #794](https://github.com/terryyin/lizard/pull/794) at `e5e3c3d77237` — Fix nested structure counts for PHP elseif branches
- [PR #804](https://github.com/terryyin/lizard/pull/804) at `995d819ba04a` — Keep ternary nesting across JavaScript and TypeScript line breaks
- [PR #807](https://github.com/terryyin/lizard/pull/807) at `01ee15e51828` — Count logical AND in a split C++ macro argument
- [PR #829](https://github.com/terryyin/lizard/pull/829) at `16a778211b9a` — Ignore nested block comments when reading Scala methods
- [PR #830](https://github.com/terryyin/lizard/pull/830) at `4a745571288e` — Preserve dollar signs in Scala method names
- [PR #844](https://github.com/terryyin/lizard/pull/844) at `670e4237882e` — Keep abstract constructor return types out of function rows
- [PR #868](https://github.com/terryyin/lizard/pull/868) at `661f4a24e0ff` — Ignore code after the Go generated-code marker

Not in this set:

- Owned by another story: #800 and #864 (SEED-091#pr-800-ts-call-type-arguments),
  #820 (SEED-091#pr-820-go-if-initializers), #845
  (SEED-091#pr-845-modified-ccn) and issue #856
  (SEED-093#website-availability).
- #866 is a planning record of an earlier look at part of this set.
- Drafts, which their authors mark as not ready.
- Declined or left with their authors earlier and unchanged since: #853, #638,
  #645, #530, #440, #401, #396, #369, #359, #349 and #306.

**Outcome:** Each member is merged, corrected, deferred to a linked story with
a reproducer, unnecessary with evidence, or paused for developer approval.
Merging needs the PR's examples and nearby controls compared through the
analyzer, the full suite on the merged result, green hosted checks on the exact
head, and the 12-launch paired bound below 3% where runtime parsing changes.

**Result (2026-12-22):**

- **Merged unchanged at the heads above:** #829, #721, #807, #844, #732, #804,
  #697, #759, #763, #794, #669. Master `3c01feae` has the tree that was tested.
- **Merged after a correction on the contributor's branch:** #712 `13cb1fc5`,
  #790 `447e027d`, #830 `9b979814`, #705 `a4de586c`, #754 `41262faf` (each a
  merge of master with its conflicts resolved) and #868 `60129812` (three
  existing comment tests had stopped being collected). Master `21fc2702` has
  the tree that was tested.
- **Deferred:** #733 (SEED-091#pr-733-statement-breaks, slows Scala), #750
  (SEED-091#pr-750-scala-interpolation) and #774
  (SEED-091#pr-774-optional-recursion). All three stay open.
- **Unnecessary:** #770. Its 69 tests pass on master since #865.
- **Already fixed in 1.26.2:** issues #693 and #863. The reporter of #863
  confirmed it. The example of #693 gives nesting depth 2 for both functions on
  the final tree.
- No comment was posted, and no issue or pull request was closed by hand.

**Proof:** Each merged PR's tests fail on `e7c1ae10` and pass on the merged
result. Full suite and `make`: 5271 passed for the first tree and 5330 for the
second, 6 skipped in each. Hosted checks were green on each merged head.

**Performance:** 12 fresh launches of 20 pairs for each comparison against
`e7c1ae10`, limit 3%. The first round measured all 18 mergeable PRs together.
Scala and Kotlin with `cognitive` missed the limit there. A second round,
planned before its first launch, measured those two without #733 and #733 alone.
Three launches with too-short batches were replaced.

| Workload | Set | Change | 95% interval |
|---|---|---|---|
| C family, API | all 18 | -1.58% | -3.20% to +0.07% |
| JS and TS, API | all 18 | +0.94% | +0.10% to +1.80% |
| JS and TS, `cognitive` | all 18 | +0.25% | -0.28% to +0.79% |
| Rust, API | all 18 | -3.60% | -4.39% to -2.79% |
| PHP, `ns` | all 18 | -0.59% | -1.85% to +0.70% |
| Perl, API | all 18 | -1.17% | -1.91% to -0.43% |
| Dart, API | all 18 | -4.62% | -6.74% to -2.46% |
| Lua, `nd` | all 18 | -6.72% | -7.42% to -6.02% |
| Swift, API | all 18 | +1.06% | +0.28% to +1.85% |
| Mixed, CLI `nd` | all 18 | +0.73% | -0.71% to +2.19% |
| Scala, `cognitive` | all 18 | +3.51% | +2.57% to +4.47% |
| Kotlin, `cognitive` | all 18 | +2.43% | +1.53% to +3.35% |
| Scala, `cognitive` | 17 without #733 | +0.56% | -0.67% to +1.80% |
| Kotlin, `cognitive` | 17 without #733 | +0.52% | -0.40% to +1.45% |
