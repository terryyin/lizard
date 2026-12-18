# Qualify Rust token counts and nested structures on a quiet host

**Identity:** SEED-091#rust-pr-qualification

**Source:** [Qualify Rust token counts and nested structures on a quiet host](../../seeds/SEED-091-deferred-pr-corrections.md#rust-pr-qualification)

## Goal and scope

Give the contributor an independent decision on each Rust fix from
SEED-089 (original batch slices 10 and 11). Protect users from incorrect
metrics and slower analysis. Both changes fit the backlog's maintenance
direction. They correct existing metrics without changing public signatures.
Other PRs, historical attribution and a redesign of match guards are out.

## Current decisions

The established start selected Story Branch Mode for qualification records.
Follow the
[PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
Preparation grants no merge or comment authority. A deferral of #858
does not prevent qualifying #861 against unchanged master.

Keep Rust lexical rules in `RustReader.generate_tokens`. Changing shared
symbol order would move other languages' token counts. For NS use the
reader's `nested_structure_keywords`, as Java and PHP do. The NS extension
selects these per file in `_start_file` and already owns the stack.
Keep CCN and nesting depth independent of NS, consistent with
[ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

These slices review contributor changes. If an owned correction edits
an oversized file, the editing slice owns its reorganization and fresh
proof. In `lizard_languages/rust.py` (323 lines) separate `RustStates`
and its recursive match handling from tokenization, keeping the reader
import and registration stable. Slice 1 owns this if needed first,
otherwise slice 2 does. In `test/testNestedStructures.py` (399 lines)
slice 2 can group reader and file-scope cases separately from C++ cases,
moving braceless branch cases to their own suite. Preserve `process_cpp`
for `testNestedStructureScopes.py`, test collection and the focused
checks below. Reassess larger repairs before editing.

## Premises checked on December 18

Both PRs were open. Against `a8743a6b`, `git merge-tree --write-tree HEAD <head>`
gave the trees below. In separate `git archive` exports under Nix Python
3.9.11, run from each export's root and check the loaded Rust module
path. Running `python -I -c` from another checkout can load its reader via
`lizard.py`'s script directory search. Use the contributor functions as
`.rs` inputs to `analyze_file.analyze_source_code` and
`FileAnalyzer(get_extensions(['NS'])).analyze_source_code`. Read
`token_count` and `max_nested_structures` respectively. The command
`python -I lizard.py -ENS <rust-inputs>` agreed with the API.

| PR and head | Merge tree | Master → candidate |
| --- | --- | --- |
| #858 `5ef71dfe` | `226ee148` | `scale` 34 → 29 tokens, lines 1–6 and CCN 2 unchanged. `count` 47 → 46 tokens from its range, NS stays 2. |
| #861 `f0d14aac` | `2efeed1f` | NS for `count`, `name`, `pick`, `scoped` changed from 2, 0, 1, 1 to 3, 1, 2, 0. Plain metrics held. |

On master with both test files overlaid, `python -m pytest -q --tb=no
test/test_languages/testRustNumberAndOperatorTokens.py test/testNestedStructures.py`
failed five token tests and all four new NS cases. Reversing just #858's
last reader change to `87c348b8` on its merge made the tuple-field test
fail alone. Both field chains then ended in a single `1.0` token.
A match with two successive `if` guards went from NS 2 to 3 under #861.
This retains the reported guard limitation. A following function with
one `if` still scored 1.

Focused check from each export in the same Nix shell:

```sh
python -m pytest -q --tb=no test/test_languages/*[Rr]ust*.py \
  test/testNestedStruct*.py test/test_extensions/testDuplicate*.py
```

#858 passed 174, #861 passed 172. Applying `git diff -U1 a8743a6b 2efeed1f`
to the #858 export passed 178 and retained both outcomes. Each run skipped
the same two unspecified cases in `testNestedStructureScopes.py`.

The [paired runner](../../../.agents/skills/lizard-process-pr/references/performance.md)
loaded each export with `Worker.receive(), measure(1), request(0)` for
plain API, NS API (six Rust files) and plain CLI (plus C++ and Python).
All returned positive durations and stable observations. `evaluate` on
20 equal pairs per case returned pass for (2, 2), bound not met for
(2, 2.06) and inconclusive for (2, 0.5) seconds. The worker omits NS
from its API digest, so assert NS separately. These are route checks.
Live inputs, host load, intervals and hosted checks belong to each decision.

## Outside-in proof for each decision

1. Refresh the complete PR, discussion, checks, head and master. Freeze
   the revisions and simulated merge in independent roots. Recheck the
   examples above and the slice controls against both sides. Inspect
   names, following functions, lines, NLOC, parameters, CCN and affected
   consumers. Run the focused check on the candidate. Investigate unexpected
   differences before timing.
2. Freeze a representative UTF-8 Rust corpus with ordinary project sources,
   reports and controls, plus a separate broad mixed-language CLI corpus.
   Record source revisions and hashes. Check load, competing processes
   and memory pressure before and during measurement. Wait for spare
   capacity. Verify the worker loads the selected roots on the frozen
   inputs first. Stop affected comparisons if the setup fails.
3. Run serially on a quiet host. Use absolute paths and a fresh ignored
   `.planning/evidence/<owner>/` result per run. Set `mode=api` with
   `extension` unset for #858 or `NS` for #861. Also run `mode=cli`
   with the mixed corpus and no extension for each PR.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$base" --candidate "$merge" --corpus "$inputs" \
  --workload "$mode" --pairs 20 --seconds 4 --limit-pct 3 \
  --out "$result" ${extension:+--extension "$extension"}
```

4. Inspect all pairs, stderr, load, module paths and stability hashes.
   Require the unrounded paired 95% upper slowdown bound below 3% for
   the slice's API. Resolve mixed CLI regressions before delivery. Retain
   contaminated, unstable or short (<1 s) runs as inconclusive. State the
   changed conditions before retrying. Profile a valid miss before
   attributing cost. Leave confirmed failures open with a linked
   correction, reproducer, expected result and remaining work.
5. Before merge, review owned corrections independently, run
   `nix develop -c python -m pytest` and `nix develop -c make` per AGENTS.md
   and the PR process, and verify applicable hooks and current required
   hosted checks. Recheck head, target and tree. Redo affected proof on
   drift. Guard an authorized merge by head SHA, confirm the landed
   revision and refresh master.
6. In the owning slice retain revisions, commands, hashes, observations,
   intervals, gate result and merge SHA or linked deferral. Keep raw
   evidence local. Missing authority, checks or valid measurements leave
   that decision pending and the story open.

## Ordered slices

### 1. Count Rust ranges, decimal literals and assignments (#858)

Type: Behavior
Status: done
Proof: `test/test_languages/testRustNumberAndOperatorTokens.py`, plain Rust API and mixed CLI under the procedure above.

Behavior: Qualify `scale` at 29 tokens. Check `0.5..1.5` as three tokens,
`2.0e-3`, `1.0f64`, `*=`, `/=` and `%=` as one each. Preserve `1.max(2)`
and separate fields in `t.0.1`, `x?.1.0` and `{ (1, (2,)) }.1.0`.
Check effects on token warnings and duplicate detection. Record #858's decision.

**Decision on December 18** — Leave [#858](https://github.com/terryyin/lizard/pull/858)
open for [the tuple field correction](../../seeds/SEED-091-deferred-pr-corrections.md#pr-858-rust-tuple-fields).
The change fits maintenance scope. Against `d0b4863f`, head `5ef71dfe`
gave merge tree `a4e8d7ffcbcfca1715151236cb1c8b4a38b55a2d`.
The focused command above passed 174 tests with two skips. Hosted run
`49529088427` passed changes, Ubuntu 3.13 and CI proof, with web skipped.

In separate Nix Python 3.9.11 exports the token controls above passed.
`scale` fell from 34 to 29 tokens with lines 1–6, NLOC 6, CCN 2 and
parameters unchanged. It cleared the warning at 30 and two identical
copies fell below the duplicate detector's 31-token sample. The next
function retained 9 tokens and CCN 1.

Rust 1.94.1 accepted all five cases in the linked reproducer with
`rustc --edition=2021 --crate-type lib --emit=metadata fields.rs`.
The negative lookbehind merged tuple indices as `0.1` in four cases.
The API and website counted 21 instead of 23, and the CLI lost four
warnings at 22. The compact chain still counted 23. This correctness
failure stopped timing and premerge clearance. No reader changes were
made here. Only planning records changed, so no refactor was needed.

### 2. Recognize Rust match and loop structures (#861)

Type: Behavior
Status: done
Proof: `TestReaderNestedStructureKeywords` in `test/testNestedStructures.py`, Rust API with NS, `-ENS` output and mixed CLI under the same procedure.

Behavior: On the actual next master, require 3 for the labeled loop
containing a `for` and `if`, 1 for a simple match, 2 with an `if` in an
arm and 0 for the `with` call. Arms alone add no level. Check NS warnings,
plain metrics and the next file's keyword selection. If #858 landed,
retain its token results. Record #861's decision separately.

**Decision on December 18** — Leave [#861](https://github.com/terryyin/lizard/pull/861)
open for [the local function correction](../../seeds/SEED-091-deferred-pr-corrections.md#pr-861-rust-local-functions).
The reader override fits maintenance scope. Against unchanged `d0b4863f`,
head `f0d14aac` gave tree `7965801c28922c02983ec58b9b6ef184d1129f55`.
The focused command above passed 172 tests with two skips. Hosted run
`49509406437` passed changes, Ubuntu 3.13 and CI proof, with web skipped.

In the separate Nix Python 3.9.11 exports, the API and CLI gave
`count`, `name`, `pick`, `scoped` NS 2, 0, 1, 1 → 3, 1, 2, 0.
Only `count` warned at 2. Plain output was identical, the following
function stayed at 1 and the next C++ file's switch and if scored 2.
Two match guards still accumulated as observed in preparation.

Rust 1.94.1 accepted the linked loop, match arm and moved declaration
controls. On the candidate, `pile_up_within_block` included an enclosing
structure in the local function's NS. The CLI warned at 1 for both
nested declarations and cleared the warning when moved before the loop.
The local function kept CCN 2, 13 tokens and nesting depth 1.
This correctness failure stopped timing and premerge clearance.
Only planning records changed, so no refactor was needed.

## Story obligations

### G1. Formatting a tuple access loses two tokens on #858
Reported: slice 1 — "The candidate counts 21 instead of 23 tokens when the tuple access spans lines."
Story clause: "Leave a confirmed failure open with a reproducer and a linked correction."
Disposition: proved by slice 1: PR #858 remains open and SEED-091#pr-858-rust-tuple-fields records the compiler-checked reproducer, expected warning and remaining qualification.

### G2. Local functions inherit a loop or match on #861
Reported: slice 2 — "A local function containing one if scores 2 and triggers a false warning."
Story clause: "Leave a confirmed failure open with a reproducer and a linked correction."
Disposition: proved by slice 2: PR #861 remains open and SEED-091#pr-861-rust-local-functions records the compiler-checked reproducer, expected NS and remaining qualification.

### G3. Successive match guards accumulate
Reported: slice 2 — "Two match guards rose from 2 to 3."
Story clause: "changes to match guard handling stay outside these decisions."
Disposition: excluded "changes to match guard handling stay outside these decisions."

## Execution observation

GitHub Actions `python-app.yml` (Python application) on
`terryyin/lizard:codex/qualify-rust-token-counts-and-nested-structures`.
Codex coordinator `hitomi-44cbe0ac`, checkout
`/Users/terryyin/git/lizard/.worktrees/qualify-rust-token-counts-and-nested-structures`,
cell `g50:8`, session 86716, PID 12596, `/tmp/dough-ci-501/watch-Y1SvGj`.
The earlier trunk claim was unobserved by this stream.

## Planning review

Slice-plan refinement was unnecessary. Each slice owns one PR decision
with observed controls and the same qualification procedure. No remaining
slice-specific concerns were identified.

## Execution complete

Product advice: Keep both fixes open until their queued corrections pass
the semantic and performance checks. The two sets of compiler-checked
controls distinguish the regressions despite passing contributor tests.
No further scope or priority change is needed. Story branch pytest and
make each passed 4,817 tests with six skipped. These checks cover the
repository with the qualification records, without either candidate.
