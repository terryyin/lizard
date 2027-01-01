---
id: SEED-109
status: active
scope: one story
---

# SEED-109 — PHP nullable types

<a id="php-nullable-review"></a>

### Finish the PHP nullable type fix in PR #911 after maintainer approval

**Identity:** SEED-109#php-nullable-review
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal** — PHP users should see the same complexity for `?int` and `int|null`.
The January 1 review (SEED-108) corrected [PR #911](https://github.com/terryyin/lizard/pull/911)
at `ae20e8d6d449ae94ea707c361fbac9c4f9866fef`. After maintainer approval,
[the second attempt](https://github.com/terryyin/lizard/actions/runs/53076183512/attempts/2)
passed the change check, Ubuntu 3.13 build and CI proof on that commit.

**Scope** — Check that #911 is open and ready for review. Verify the exact
head, base, discussion and applicable checks before merging with the head
guarded. Recheck affected evidence if code or tests move. Verify the result
and CI on master. The maintenance direction covers this existing metric fix.

**Key examples** — The CCN of `find(?int $id, ?string $email = null): ?User`
with a simple return falls from 4 to 1. Its nesting depth falls from 3 to 0
and cognitive complexity from 2 to 0. Keep the decision in
`$ok ? clone $obj : null` and in ternaries with `new` or `throw`. An
attributed nullable reference or promoted property adds no decision.

**Local proof** — Merging that head into `00aa0e15` produced tree
`7a7d0567af1df57b1b17cf0138ab98486dac8814`. The Nix suite passed 6,643
tests with 6 skipped and `make` passed. Over 12 launches of 20 alternating
pairs per workload, the PHP API on 63 inputs took 0.70% longer (95% interval
+0.46% to +0.93%) and the 1,289-file CLI took 0.14% longer (−0.22% to
+0.50%). Both upper bounds were below 3%.

**Merge** — The PR was open and ready with no outstanding reviews or
discussion. GitHub merged the verified head into `f6dbc1c8` as
[`d052d28e`](https://github.com/terryyin/lizard/commit/d052d28efd44deaab0100ad9eb698ae599465b7d).
The parents and tree matched the predicted merge. The only differences
from the local proof tree were under `.planning`. No comment was posted.

**Verification** — On the merged revision, all 23 targeted PHP tests passed.
The full suite passed again with 6,643 tests and 6 skips, and `make` passed.
The [master run](https://github.com/terryyin/lizard/actions/runs/53109180684)
passed on Ubuntu and Windows with Python 3.8, 3.13 and 3.14, including
the workflow's change check and CI proof. No web files changed, so the
workflow skipped the web job.
