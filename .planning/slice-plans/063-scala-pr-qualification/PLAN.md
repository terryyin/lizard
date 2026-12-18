# Qualify the Scala backtick and signature fixes together

**Identity:** SEED-091#scala-pr-qualification

**Source:** [Qualify the Scala backtick and signature fixes together](../../seeds/SEED-091-deferred-pr-corrections.md#scala-pr-qualification)

**Hold** — awaiting story refinement — not ready for slice-plan refinement or execution.
Resume with `dough-story-refinement` on the identity above and realign this
plan against current evidence before assessing it again.

## Goal and scope

Give Scala users and contributors a separate decision on each linked fix.
These are original slices 8 and 9 of SEED-091#pr-batch-performance-qualification.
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

### 1. Preserve the complete backtick name (#823)

Type: Behavior
Status: planned
Proof: Scala `api` and `api-parameters`, `test/test_languages/testScala.py` and mixed CLI.

Behavior: Report `request#42 keeps the default status` and the following `timeout` from the linked example.

### 2. Read the full curried signature (#826)

Type: Behavior
Status: planned
Proof: Scala `api` and `api-parameters`, `test/test_languages/testScala.py` and mixed CLI. Whichever lands second must retain both examples, including the backtick rule in `generate_tokens`.

Behavior: Report `send` through line 5 with CCN 2, parameters `message` and `options`, then `stop`. Preserve the tokenizer correction.
