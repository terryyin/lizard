---
id: SEED-080
status: active
scope: one story
---

# SEED-080 — Do the Lizard process issue and the proc…

<a id="ad-hoc-work"></a>

### Do the Lizard process issue and the proc…

**Identity:** SEED-080#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Carry out the work requested in this session.

**Scope (frozen 2026-11-29 02:25 UTC):** open non-draft issues and pull
requests created or updated in the past 48 hours. No open issue qualified.
Members:

- [PR #853](https://github.com/terryyin/lizard/pull/853) — replace `pathspec`
  with `gitmatch` for `.gitignore` file discovery (head `7f92122a`).
- [PR #803](https://github.com/terryyin/lizard/pull/803) — count logical
  object operands in grouped JavaScript initializers (head `781a8988`).

**Outcome:** each member reaches an evidenced disposition (merged, deferred to
a linked correction, unnecessary, or paused for developer approval).

**Dispositions:**

- PR #803 — merged unchanged at head `781a8988` (within direction: fixes
  existing cognitive counting). Master scored `select` cognitive 1 where the
  `||` and `if` give 2; the PR's 4 cognitive tests fail on master and pass on
  the head. A reader-only alternative that abandons the provisional signature
  at `||`/`&&` failed 4 of the PR's tests, so the ND and cognitive recovery is
  needed. 15,292 functions in a 1,501-file JS corpus kept identical CCN,
  cognitive, ND, NS and boundaries. Paired timing with ND: API upper bound
  +0.68%, CLI +0.91% (a first CLI run under load 22 was inconclusive).
  Full pytest (4135 passed) and `make` passed on the head.
- PR #853 — not proceeding, by developer decision 2026-11-29. Replacing the
  `pathspec` runtime dependency with a 0.x `gitmatch` plus a PathSpec
  compatibility shim changes packaging beyond the near-future direction;
  `gitmatch` 0.3.0 requires Python 3.10 while Lizard supports 3.8, and MPL-2.0
  imposes nothing on Lizard as an unmodified dependency. Left open, no comment.
