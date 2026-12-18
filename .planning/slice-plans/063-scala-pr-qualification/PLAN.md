# Qualify the Scala backtick and signature fixes together

**Identity:** SEED-091#scala-pr-qualification

**Source:** [Qualify the Scala backtick and signature fixes together](../../seeds/SEED-091-deferred-pr-corrections.md#scala-pr-qualification)

## Goal and scope

Decide whether each Scala fix can land without losing methods, corrupting
parameters or slowing analysis beyond the story's limit. These are the
[December review](https://github.com/terryyin/lizard/blob/4f81f42d/.planning/seeds/SEED-089-ad-hoc-work.md)
batch's original slices 8 and 9. Each can finish independently. Exclude
other PRs, cumulative attribution and unrelated parser work.

## Current decisions

Use Trunk Mode (`--trunk`) for authorized delivery. Follow the
[PR process](../../../.agents/skills/lizard-process-pr/SKILL.md). Both
changes fit the backlog's bug fixing direction and preserve the public
API. Preparation grants no authority to merge, push to forks or comment.

Keep one Scala token generator. #823 groups the complete quoted identifier
before name handling strips the delimiters. #826 uses the shared
`tokens_in_span(..., macros=False)` route so a standalone hash cannot
consume the line. Its signature states feed the existing function's
parameters and parameter count. Preserve master’s member-name handling
and the custom token path. Use ADR 0001, Ubiquitous language for Lizard
domain concepts (`docs/adrs/0001-ubiquitous-language-accepted.md`).

## Outside-in proof for each decision

1. Refresh the PR packet, discussion, diff, checks, head and master.
   Freeze the two revisions and simulated merge tree. Use independent
   checkouts. Run the linked PR's first Scala block verbatim through
   `analyze_file.analyze_source_code(filename, source).function_list`
   using the object's name plus `.scala` as the filename
   on each side. Compare ordered names, start/end lines, CCN, parameters
   and counts. Use real readers. Check the slice's controls and any
   changes to adjacent functions, token counts, extensions and CLI output
   before timing. From each root run the focused suite below, including
   any successor Scala test modules if cases move.

```sh
nix develop -c python -m pytest test/testLanguages.py test/test_languages/testScala.py \
  test/test_languages/testScalaDeclarations.py test/test_languages/test_scala_multiline_strings.py
```

2. Before each comparison, freeze a representative, revision-pinned
   Scala library sample plus both reports, contributor cases and controls
   in a UTF-8 source directory. Use it for both API modes. Freeze a broader
   mixed-language source directory including Scala for CLI. Record selections
   and hashes before timing. On the selected host check `uptime`,
   `ps -A -o %cpu,comm` and memory pressure before and during runs. Require
   spare capacity without a competing build, browser suite, benchmark or
   sustained pressure. Wait for quiet without disturbing other work.
   Run one worker cycle on the actual inputs to check module paths and
   stable results. Stop the affected comparison if setup fails.
3. Run the [paired protocol](../../../.agents/skills/lizard-process-pr/references/performance.md)
   serially in the same Nix environment. Use absolute paths, one fresh
   ignored `.planning/evidence/<owner>/` result per run, and set `mode` to
   `api`, `api-parameters` and `cli` in turn with the corresponding inputs.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$base" --candidate "$merge" --corpus "$inputs" \
  --workload "$mode" --pairs 20 --seconds 4 --limit-pct 3 --out "$result"
```

4. Inspect all pairs, stderr, pre/post hashes, host load and module paths.
   Require a paired 95% upper slowdown bound strictly below 3% for **each**
   API using the unrounded verdict. Resolve mixed CLI regressions separately.
   Retain noisy runs, changed inputs and batches under one second as
   inconclusive. Record the changed conditions before retrying. Profile a
   valid miss before assigning cause. For a confirmed failure, keep the PR
   open and link a correction with reproducer, expected result, evidence
   and remaining work. Missing evidence or authority keeps a decision pending.
5. For an owned correction verify the contributor route, preserve history
   and obtain independent refactoring review. Run `nix develop -c python -m pytest`
   and `nix develop -c make` on the final candidate per AGENTS.md and the PR
   process. Check applicable hooks and required hosted jobs on the final head.
   Refresh head, base and tree, repeating affected checks and timing on
   drift. Guard an authorized merge by exact head SHA, verify acceptance,
   and refresh master before the next comparison. Record commands, revisions,
   hashes, host conditions, intervals, observations and merge SHA or linked
   deferral per slice. Keep raw evidence local and both decisions accounted for.

## Premises and observations

December 18, Nix Python 3.9.11 in the preparation worktree. Both PRs were
open. At master `92210b96`, `git merge-tree --write-tree HEAD <head>`
produced the independent trees below. Exported `lizard.py lizard_core
lizard_languages lizard_ext test` via `git archive` for each tree and base.
Ran the API above with `python -I` from outside the exports, prepending
only the selected root and verifying loaded Lizard module paths. Ran
the focused files above with `python -m pytest -q --tb=no -o addopts=`
from each export. Line 1 is the opening object in each PR report.

| Input | Observed result | Focused suite |
| --- | --- | --- |
| Master | No functions in Requests. Mailbox gives `send` through 3, CCN 1, parameters `message, Int`, then `stop`. | 72 passed |
| #823 `10e11898` → `2eae00d6` | Full name at 2, `timeout` at 3. Mailbox still ends `send` early. | 73 passed |
| #826 `0ae4221f` → `729002e4` | `send` at 2–5, CCN 2, `message, options`, then `stop` at 6. Requests gives only `request` as the first name. | 94 passed |
| Combined without the backtick pattern | Only `timeout` survives in Requests. Renaming `send` as in the seed leaves only `stop`. | 4 failed, 91 passed |
| Combined with the pattern | Both reports and the renamed `send` match the seed. | 95 passed |

Used `git merge-file -p <823> <master> <826>` on the exported Scala reader
and test file. Only `generate_tokens` conflicted. Keeping #826's side
lost four quoted-name cases. Restoring #823's pattern immediately before
`addition = _SIGNATURE_TOKENS + addition`, after computing `custom`, gave
reader blob `eaeedbb0` and test blob `d30a8432`. With the combined tests
on unchanged master, all five selected by `-k 'hash_in_a_backtick_name or
multiline_default_in_a_second_parameter_list or process_operators_do_not_count
or projected_parameter_with_a_quoted or signature_tokens_take_priority'` failed.

For base, both single trees and the resolved combination,
`paired_benchmark.Worker.receive(), measure(1), request(0)` returned valid
paths, positive durations and stable observations for both API modes on
the reports, renamed method and hash controls, plus CLI with `lizard.py`
added. `evaluate` on 20 identical pairs of (2, 2), (2, 2.06) and (2, 0.5)
seconds returned passes, bound-not-met and inconclusive-short-batches.
These establish the route only. Concurrent browser and Node work precluded
quiet timing. The PRs' prior timings against `8e19b347` cannot clear the
live target. Execution owns the actual corpus, quiet window and live checks.

## Ordered slices

### 1. Preserve complete backtick names (#823)

Type: Behavior
Status: planned
Proof: Run the shared procedure on [#823](https://github.com/terryyin/lizard/pull/823).
Check the full `set asScala` name, nested `match`, a call named `def` in
backticks and unchanged ordinary symbolic declarations in `testScala.py`.

Behavior: Given Requests, qualify the change when both methods and their
lines match the seed and the gates pass. Retain a separate decision even
if #826 is deferred.

### 2. Read all parameter lists before the body (#826)

Type: Behavior
Status: planned
Proof: Run the shared procedure on [#826](https://github.com/terryyin/lizard/pull/826)
including its December 15 tokenizer revision. Check abstract declarations
and the following method, anonymous `using` (one slot, no name), token
offsets and custom separators. In a method with a `Bus#Event` parameter,
keep the body’s `if` (CCN 2). Compare `a #&& b #|| c` (CCN 1) with
`a && b || c` (CCN 3).

Behavior: Given Mailbox, qualify the change when the tuple default leaves
the full signature, body and following method visible as in the seed.
If #823 landed, compare the reconciled candidate against that new master.
Require both reports and the renamed method together. Whichever PR lands
second owns this check. A pending first decision cannot clear the second
against an assumed future base.

## Plan review

Each slice owns one independent decision within 15 active minutes, excluding
commands under the slice clock. Reassess substantial repairs before proceeding.
For owned edits, preserve `ScalaReader` imports and pytest discovery.
In slice 2, `lizard_languages/scala.py` grows from 237 to 325 lines
(317 combined). When reconciling the reader, separate token generation
and preprocessing from Scala states. If editing `testScala.py` (680 lines
on master, 1,020 combined), the editing slice groups tests by tokenization,
method names, parameter lists, result types, expression continuations
and body boundaries, sharing the analyzer helper. Keep each module within
250 lines and rerun discovery and all moved assertions.

Slice-plan refinement was unnecessary. The conflict has a tested resolution
and each PR owns its own proof and disposition. No remaining slice-specific
concern identified.

## Story obligations
