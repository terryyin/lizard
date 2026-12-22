---
id: SEED-096
status: active
scope: one story
---

# SEED-096 — Review this week's open Lizard pull requests and issues

<a id="weekly-pr-review"></a>

### Review this week's open Lizard pull requests and issues

**Identity:** SEED-096#weekly-pr-review
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"planless"}
```

**Goal:** Each pull request and issue in this week's frozen set has an
evidenced disposition: merged, already fixed, deferred to its existing
owner, or held with the unmet gate named.

**Beneficiary:** Lizard users who need accurate analysis, and contributors
who need a decision on an open pull request or issue.

**Scope (frozen 2026-12-20 10:20 UTC):** non-draft pull requests and issues
that were created or updated on or after 2026-12-13.

Already owned, so this story does not take them over:

- [Issue #856](https://github.com/terryyin/lizard/issues/856) stays with
  [SEED-093#website-availability](SEED-093-website-availability.md#website-availability).
- [PR #864](https://github.com/terryyin/lizard/pull/864) is the in-progress
  delivery of SEED-091#pr-800-ts-call-type-arguments.
- [PR #865](https://github.com/terryyin/lizard/pull/865) merged on master and
  SEED-091#pr-770-kotlin-expression-bodies is done.
  [PR #770](https://github.com/terryyin/lizard/pull/770) is still open.
- These open pull requests already have SEED-091 stories: #770, #820,
  #845, #733, #750, and #774. SEED-091#pr-820-go-if-initializers is Taken.
  SEED-091#pr-733-statement-breaks, SEED-091#pr-750-scala-interpolation,
  and SEED-091#pr-774-optional-recursion are queued. Pull request #781
  merged, and pull request #729 was closed after its story landed. Pull
  requests #667, #669, #697, #703, #705, #712, #721, #732, #745, #752,
  #754, #759, #763, #794, #804, #811, #822, #829, #830, #838, #844, and
  #861 also merged on master after this set was frozen.

This story reviews the rest:

- [Issue #693](https://github.com/terryyin/lizard/issues/693)
- [Issue #863](https://github.com/terryyin/lizard/issues/863)
- [PR #669](https://github.com/terryyin/lizard/pull/669) at `0f33e564f5d5`
- [PR #697](https://github.com/terryyin/lizard/pull/697) at `cfdeb620c229`
- [PR #705](https://github.com/terryyin/lizard/pull/705) at `3ce9585745ba`
- [PR #712](https://github.com/terryyin/lizard/pull/712) at `9e6dcf864c11`
- [PR #721](https://github.com/terryyin/lizard/pull/721) at `c77f8c5c0851`
- [PR #732](https://github.com/terryyin/lizard/pull/732) at `60afc3805fba`
- [PR #733](https://github.com/terryyin/lizard/pull/733) at `8e099ffbf828`
- [PR #750](https://github.com/terryyin/lizard/pull/750) at `9a04c898197b`
- [PR #754](https://github.com/terryyin/lizard/pull/754) at `6cc5ecbf25b3`
- [PR #759](https://github.com/terryyin/lizard/pull/759) at `a4275f81ee34`
- [PR #763](https://github.com/terryyin/lizard/pull/763) at `58b934541c70`
- [PR #774](https://github.com/terryyin/lizard/pull/774) at `dbcb04308adc`
- [PR #794](https://github.com/terryyin/lizard/pull/794) at `f4a0784a04ac`
- [PR #804](https://github.com/terryyin/lizard/pull/804) at `995d819ba04a`
- [PR #829](https://github.com/terryyin/lizard/pull/829) at `16a778211b9a`
- [PR #830](https://github.com/terryyin/lizard/pull/830) at `4a745571288e`
- [PR #844](https://github.com/terryyin/lizard/pull/844) at `670e4237882e`

**Direction:** Maintenance of existing readers and metrics is inside the
near-future direction when a change does not add a CLI option, output
column, or public API. A change to what nesting depth means is not.

## Dispositions

**Issue #693 — already fixed, still open.** On master `038f924`, `plain`
and `logical` both report nesting depth 2. The maintainer already shipped
that in 1.26.2 and the reporter accepted the workaround. Closing it was
refused: the GitHub token cannot close issues (`Resource not accessible by
integration`).

**Issue #863 — already fixed, still open.** On master `038f924`, the
mixed-case example reports `first` and `second` at CCN 4 on lines 3–9 and
10–16, and a bare `end` keeps both procedures. The reporter confirmed
1.26.2 against the full code base. The same token refusal left the issue
open.

**Issue #856 — still open, owned by SEED-093.** The bare domain did not
answer within 20 seconds and `www.lizard.ws` returned HTTP 500.

**Pull requests #712, #829, #830, and #844 — merged on master.** This
review had held them because the paired 12-launch performance bound and
`make` on a simulated merge were not run. They later merged on master
(`fa10b96b`, `0feed13e`, `d236b4b7`, `4f69c64d`).

**Pull requests #669, #697, #705, #721, #732, #754, #759, #763, #794, and
#804 — merged on master.** This review had listed them and not compared
them. They later merged on master.

**Pull requests #733, #750, and #774 — still open, owned by SEED-091.**
SEED-091#pr-733-statement-breaks, SEED-091#pr-750-scala-interpolation, and
SEED-091#pr-774-optional-recursion are queued. This story does not take
them over.
