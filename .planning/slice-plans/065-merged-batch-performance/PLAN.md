# Settle the cumulative cost of 22 PRs merged in the December 15 review

**Identity:** SEED-091#merged-batch-performance

**Source:** [Settle the cumulative cost of 22 PRs merged in the December 15 review](../../seeds/SEED-091-deferred-pr-corrections.md#merged-batch-performance)

**Hold** — awaiting story refinement — not ready for slice-plan refinement or execution.
Resume with `dough-story-refinement` on the identity above and realign this
plan against current evidence before assessing it again.

## Goal and scope

Settle the cost users already experience from the 22 SEED-089 merges.
Original slices 12–14 own measurement, 15–17 own conditional correction.
Exclude pending PRs and unrelated tuning. No dependency on later merges.

## Current decisions and outside-in proof

Use the [paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md)
on independent exports of the fixed revisions, retaining source and corpus
hashes, interpreter, commands, raw pairs and intervals. Recover the review's
corpora or explicitly identify reconstructed inputs and their limitations.
Inspect competing load and memory. Run one comparison at a time on a quiet
host. Require a paired 95% upper slowdown bound strictly below 3%. Retain
invalid or noisy runs for diagnosis and repeat under changed conditions.

`git log --first-parent 426fee21..8830a9b3` shows SEED-088 work before
the 22 merges. Keep the requested endpoints. Compare also with `ef4b097a^1`
to separate that earlier work before blaming a merged change. For valid
misses, profile and isolate the responsible delta. Recheck on current
master and refine the affected repair around the observed owner before
editing. Reuse shared owners for shared costs and verify each consumer.
Follow local-change qualification, independent review and AGENTS.md's
full pytest and make checks for repairs. Preserve the December corrections
through high-level regression cases on both sides.

## Ordered slices

### 1. Resolve the JS/TS API with `cognitive` interval

Type: Behavior
Status: planned
Proof: Retain the paired interval, input hashes and attribution. Keep plain JS/TS API as the passing control. Distinguish unrelated intervening changes using the parent of the first merge.

Behavior: Compare JS/TS API with `cognitive` at `8830a9b3` against `426fee21` on a quiet host. If cost persists, profile both sides and isolate the responsible change.

### 2. Resolve the Rust API interval

Type: Behavior
Status: planned
Proof: Retain the paired interval, input hashes and attribution. Distinguish unrelated intervening changes using the parent of the first merge.

Behavior: Compare Rust API at `8830a9b3` against `426fee21` on a quiet host. If cost persists, profile both sides and isolate the responsible change.

### 3. Resolve the Ruby API interval

Type: Behavior
Status: planned
Proof: Retain the paired interval, input hashes and attribution. Distinguish unrelated intervening changes using the parent of the first merge.

Behavior: Compare Ruby API at `8830a9b3` against `426fee21` on a quiet host. If cost persists, profile both sides and isolate the responsible change.

### 4. Remove confirmed JS/TS cognitive overhead

Type: Behavior
Status: planned
Proof: Recheck the same corpus, current master and the historical comparison with the isolated correction. Show preserved analyzer outputs, affected API and mixed CLI intervals and full checks. If unnecessary, record why with evidence.

Behavior: If the comparison confirms excess cost that still exists on current master, correct the profiled owner and preserve the merged fixes.

### 5. Remove confirmed Rust overhead

Type: Behavior
Status: planned
Proof: Recheck the same corpus, current master and the historical comparison with the isolated correction. Show preserved analyzer outputs, affected API and mixed CLI intervals and full checks. If unnecessary, record why with evidence.

Behavior: If the comparison confirms excess cost that still exists on current master, correct the profiled owner and preserve the merged fixes.

### 6. Remove confirmed Ruby overhead

Type: Behavior
Status: planned
Proof: Recheck the same corpus, current master and the historical comparison with the isolated correction. Show preserved analyzer outputs, affected API and mixed CLI intervals and full checks. If unnecessary, record why with evidence.

Behavior: If the comparison confirms excess cost that still exists on current master, correct the profiled owner and preserve the merged fixes.
