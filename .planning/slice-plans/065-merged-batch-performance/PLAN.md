# Settle the cumulative cost of 22 PRs merged in the December 15 review

**Identity:** SEED-091#merged-batch-performance

**Source:** [Settle the cumulative cost of 22 PRs merged in the December 15 review](../../seeds/SEED-091-deferred-pr-corrections.md#merged-batch-performance)

## Goal and scope

Give each of the three open workloads a verdict and remove a confirmed
slowdown that current master still has. The story holds the endpoints,
bound and exclusions. A finished verdict is useful even if no correction
follows.

## Current decisions

- Reuse the [paired runner](../../../.agents/skills/lizard-process-pr/references/performance.md)
  unchanged. No new benchmark machinery.
- Use the December corpus, not a reconstruction. It holds snippets from
  Lizard's own tests and the reviewed PRs, so it stresses unusual syntax in
  tiny files. State that limit with the verdicts.
- Read each valid interval this way:

| Interval | Verdict |
| --- | --- |
| Upper bound below 3% | Passes |
| Upper bound 3% or more, lower bound above 0 | Confirmed slowdown |
| Upper bound 3% or more, lower bound 0 or less | Inconclusive |

- An inconclusive verdict stays pending and the story stays open.
- One launch's interval is not enough to decide. In slice 1 the same
  `6207deb0` to `8830a9b3` comparison gave [-1.91%, 0.20%] and then
  [3.69%, 4.51%]. The undisturbed early pairs of the first run already
  averaged about 0%, so the shift is between launches, which the runner's
  interval leaves out. Fixed before launch: run each comparison 12 times
  with fresh workers (runner unchanged, 20 pairs, `--seconds 1.2`), rotating
  through the comparisons, plus `8830a9b3` against itself as a control. Take
  each launch's mean log ratio as one observation and form the 95% interval
  with t(11) = 2.201. Keep every launch, read the interval with the table
  below, and add no launches afterwards. This replaces the single-launch
  intervals and the retry rule.
- Rust and Ruby need only the `426fee21` comparison, because SEED-088 did
  not change their work (see the premises). Run TS/JS cognitive from
  `6207deb0` too.
- A correction keeps the existing owner and the merged behavior. If the
  cost cannot go without losing a fix, stop and ask the developer.

## Premises

Observed on December 18 at `a9767628` with Nix Python 3.9.11, on
`git archive` exports of `lizard.py lizard_core lizard_languages lizard_ext`.

| Premise | Observation |
| --- | --- |
| The December corpus survives | All 2,110 files match `corpus.sha256`, whose own SHA-256 is `b4d77ddde5a862e059f8e6354409c7963296dfddbe5233760d51111711ac8c66`, the value recorded in the December session. A verified copy with `sets/` is in `$HOME/.cache/lizard-SEED-091-merged-batch`. |
| The runner works on every revision | `paired_benchmark.Worker` completed a ready, measure and stability cycle for all three workloads and plain TS/JS at `426fee21`, `6207deb0`, `8830a9b3` and `a9767628`. Files: 861 TS/JS, 81 Rust, 97 Ruby. |
| SEED-088 left Rust and Ruby alone | Output hashes and total call counts are identical at `426fee21` and `6207deb0`. |
| Current master has the same Rust and Ruby work as the landed trunk | Output hashes and total call counts are identical at `8830a9b3` and `a9767628`. |

Python and C calls for one pass over each corpus, counted with
`sys.setprofile`. Host load does not affect them:

| Workload | `426fee21` | `6207deb0` | `8830a9b3` | `a9767628` |
| --- | --- | --- | --- | --- |
| TS/JS cognitive | 1,727,071 | 1,755,324 | 1,731,525 | 1,706,670 |
| Rust | 111,913 | 111,913 | 112,267 | 112,267 |
| Ruby | 120,529 | 120,529 | 120,579 | 120,579 |

The counts suggest little or no lasting cost. The TS/JS rise came from
SEED-088 and is gone on current master. They are a lead, not a verdict:
they do not show time spent inside a call, such as a slower regular
expression. Only the paired intervals decide.

No timing was taken, because another benchmark was using the host. Whether
the host is quiet is checked in slice 1, before each run.

## Outside-in proof

| Promise | Owner and proof |
| --- | --- |
| A verdict for each workload | Slice 1: paired intervals |
| The 22 PRs separated from SEED-088 | Slice 1: the `6207deb0` comparison |
| Surviving slowdown removed, fixes kept | Slice 2: before and after intervals, focused tests, full checks |

## Ordered slices

### 1. Settle the three open verdicts

Type: Behavior
Status: done
Proof: one retained runner JSON per comparison with a valid verdict, plus the host observations.

Behavior: Given the December corpus and exports of the fixed revisions,
when each comparison runs alone on a quiet host, each workload is recorded
as passing, confirmed slower or inconclusive.

Verify `corpus.sha256` first. Before and during each run check `uptime`,
`ps -A -o %cpu,comm` and memory. Wait while another benchmark, build or
browser suite is running, and leave other processes alone. Run serially
(the decision above replaces `--seconds 4` with 12 launches at 1.2):

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$exports/$base" --candidate "$exports/8830a9b3" \
  --corpus "$HOME/.cache/lizard-SEED-091-merged-batch/sets/$set" \
  --workload api --pairs 20 --seconds 4 --limit-pct 3 \
  --out "$result" ${extension:+--extension "$extension"}
```

| `set` | `extension` | `base` |
| --- | --- | --- |
| `tsjs` | `cognitive` | `426fee21`, then `6207deb0` |
| `rust` | unset | `426fee21` |
| `ruby` | unset | `426fee21` |

For a slowdown confirmed against the 22 PRs, also compare `426fee21` with
current master. Record the commands, revisions, intervals and verdicts here.
Put raw output in the ignored `.planning/evidence/` directory.

#### Result, December 19

72 serial launches, 12 per row, all valid and all kept:

| Workload | Comparison | Change | 95% interval | Verdict |
| --- | --- | --- | --- | --- |
| Control (TS/JS cognitive) | `8830a9b3` with itself | 0.21% | [-0.58%, 1.00%] | No bias seen |
| TS/JS cognitive | `426fee21` to `8830a9b3` | 3.55% | [2.72%, 4.38%] | Confirmed slowdown |
| TS/JS cognitive | `6207deb0` to `8830a9b3` | 1.38% | [0.92%, 1.85%] | Passes |
| TS/JS cognitive | `426fee21` to master `9b787973` | 2.09% | [1.58%, 2.60%] | Passes |
| Rust | `426fee21` to `8830a9b3` | 1.96% | [1.52%, 2.41%] | Passes |
| Ruby | `426fee21` to `8830a9b3` | -0.69% | [-0.92%, -0.46%] | Passes |

- The 22 PRs are cleared on all three workloads. The TS/JS miss from
  `426fee21` disappears from `6207deb0`, so the rest is SEED-088's.
- Passing means below 3%, not free: Rust and TS/JS cognitive are measurably
  slower by about 2% and 1.4%. The corpus is small files with unusual
  syntax, so these figures may not match ordinary projects.
- Rust and Ruby were not timed on current master. Their work there is the
  same as at `8830a9b3` (see the premises).
- Trunk has since moved to `37f80b86`. Its only analyzer change is
  `lizard_languages/scala.py`, which none of these workloads run.
- The earlier single launches, superseded: TS/JS from `426fee21`
  [2.67%, 4.01%] and [3.59%, 4.28%]; from `6207deb0` [-1.91%, 0.20%] and
  [3.69%, 4.51%]; to master [1.00%, 1.78%]; Rust [0.61%, 2.78%]; Ruby
  [-2.80%, -0.83%].
- Host: 16 cores, one-minute load at most 3.6 around launches. A local
  dashboard used up to one core throughout and was left running. Short
  system indexing jobs appeared now and then.
- Raw files: `.planning/evidence/065/launches/`, local to this checkout.

Learning: launch means for one comparison spread by up to about 4.7 points,
so a single run of the paired runner cannot settle a 3% bound by itself.

### 2. Remove a confirmed slowdown that current master still has

Type: Behavior
Status: done
Proof: the same comparison against corrected master passes, outputs on the corpus are unchanged, and the full checks pass.

Behavior: Given a workload that slice 1 confirms as slower on current
master, when its responsible code is corrected, the workload passes the
bound and every merged fix still holds.

**Outcome, December 19:** no code change. No workload is a confirmed slowdown
on current master (TS/JS cognitive [1.58%, 2.60%]; Rust and Ruby pass at
`8830a9b3` with the same work as master).

If slice 1 confirms none, mark this slice done with that evidence and change
no code. If it confirms more than one, split this slice by workload first.

Profile both sides and confirm the cause by removing the suspected change in
a scratch export. First places to look:

- Rust: `_function_dec` and `preprocess` in `lizard_languages/rust.py`, and
  the interpolation pattern in `generate_tokens`.
- Ruby: the append scan in `lizard_languages/js_style_regex_forward_scan.py`.
- TS/JS: parameter-end handling in `lizard_ext/cognitive_candidates.py` and
  `cognitive_counter.py`.

Compare output hashes before and after the correction. Run the affected
language or extension tests, then qualify the correction as a
[local change](../../../.agents/skills/lizard-process-pr/SKILL.md#qualify-a-local-change),
including a mixed CLI comparison. Finish with the checks AGENTS.md requires:
`nix develop -c python -m pytest` and `nix develop -c make`.

## Concerns

Plan refinement was not needed: the six earlier slices became two because the
three measurements share one proof loop. Slice 2 cannot be sized until
slice 1 reports. Slice 1 is the early probe that bounds it. No other
slice-specific concern was identified.

## Execution complete

Product advice: no backlog or scope change is needed for this story. Suggest
updating the paired-timing guidance in
`.agents/skills/lizard-process-pr/references/performance.md` to judge a 3%
gate from several fresh launches, because one launch's interval can be off by
several points. Earlier single-launch passes and failures near 3% carry the
same doubt. The developer decides whether to take this on.
