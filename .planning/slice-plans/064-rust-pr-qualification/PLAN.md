# Qualify Rust token counts and nested structures on a quiet host

**Identity:** SEED-091#rust-pr-qualification

**Source:** [Qualify Rust token counts and nested structures on a quiet host](../../seeds/SEED-091-deferred-pr-corrections.md#rust-pr-qualification)

**Hold** — awaiting story refinement — not ready for slice-plan refinement or execution.
Resume with `dough-story-refinement` on the identity above and realign this
plan against current evidence before assessing it again.

## Goal and scope

Give Rust users and contributors a separate decision on each linked fix.
These are original slices 10 and 11 of SEED-091#pr-batch-performance-qualification.
Each decision stands on its own. Other PRs and historical cost belong elsewhere.

## Current decisions and outside-in proof

Use Trunk Mode for authorized merges. Follow the
[PR process](../../../.agents/skills/lizard-process-pr/SKILL.md) and
[paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md).
For each slice refresh the exact head, discussion and master, compare the
report and nearby controls through the analyzer before timing the simulated
merge. Freeze representative sources, examples, controls and mixed CLI inputs.
Inspect load and competing work. Run serially on a quiet host. Record the
revisions, commands, hashes and all intervals. Require each API's paired
95% upper slowdown bound strictly below 3%. Keep invalid or noisy evidence
pending for a quiet retry. Link confirmed deferrals with a reproducer.
Check shared consumers, full pytest and make under Nix (AGENTS.md), review
owned corrections and verify applicable current hosted checks. Revalidate
tree, head and base, guard by SHA and confirm the merge before updating
the baseline. Retain one evidenced disposition per PR.

## Ordered slices

### 1. Count Rust ranges, literals and assignments (#858)

Type: Behavior
Status: planned
Proof: `test/test_languages/testRustNumberAndOperatorTokens.py`, plain Rust API and mixed CLI.

Behavior: Report 29 tokens in the contributor test and preserve distinct fields in `x?.1.0` and `}.1.0`.

### 2. Recognize Rust match and loop structures (#861)

Type: Behavior
Status: planned
Proof: `test/testNestedStructures.py`, Rust API with `NS` and mixed CLI.

Behavior: With `-ENS`, `count` reports 3, `name` 1, `pick` 2 and `scoped` 0. Arms add no level.
