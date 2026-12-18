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
Status: done
Proof: Run the shared procedure on [#823](https://github.com/terryyin/lizard/pull/823).
Check the full `set asScala` name, nested `match`, a call named `def` in
backticks and unchanged ordinary symbolic declarations in `testScala.py`.

Behavior: Given Requests, qualify the change when both methods and their
lines match the seed and the gates pass. Retain a separate decision even
if #826 is deferred.

### 2. Read all parameter lists before the body (#826)

Type: Behavior
Status: done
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

## Qualification evidence, December 18

The local evidence root is `.planning/evidence/scala091/` and the independent
exports are in `~/.cache/scala091-5326/`. Worker reports and literal command
records are under `git rev-parse --git-path open-dough/evidence`. Use the
commands above and the resume recipe in `report823.md`. Both packets were
captured with `pr_packet.py capture`. The packet base 3541e6a3 predates
master's member-name changes. Use the live master below for comparisons.

On Territory.local (16 CPUs, 48 GiB, Nix Python 3.9.11), freeze.py selected
52 Scala library files by SHA256 ordering of paths at scala/scala
3f6bdaeafde17d790023cc3f299b81eaaf876ca3 plus 31 report, contributor and
control files. CLI adds 105 Python and JS/JSX sources from 13287037.
Manifest SHA256 values for the 83 and 188 files respectively are
`13991c4b114d0ec2cdc232ad52a0a97cf0e0f9f5ca09512f5e460fb93cc6628c` and
`d46e75e30cc727d562c609319898822a5b57ed17b06c2a878781264d5959cb26`.

### #823 pending

Bug fix within backlog direction, no public signature changes. Master
13287037cccc6bc77fb90fb6dd0b780d37502ef3 plus
10e118984dbb9fa0506ca6484dad2bfe5ee9aed3 yielded merge tree
87253c8a531160e5527bba4e47d41583e77d5c1e. Focused tests passed 72/73
on master/merge. Pytest and make on the merge each passed 4,818 with 6
skipped. Applicable Ubuntu 3.13 build, changes and ci-proof passed in run
49022332642. Web and Windows do not apply.

check.py found no functions in Requests on master. The merge returns
`request#42 keeps the default status` at 2 and `timeout` at 3, each CCN 1,
eight tokens, no parameters. CLI agrees. Nested match, full set asScala,
quoted def call and ordinary symbols passed. Grouping tokens also removes
spurious cognitive and nesting counts. The Mailbox signature still ends
early, including in the renamed case. All three worker modes were stable.

The 20-pair api run in 823-api.json gave +3.915% [−3.321%, +11.692%].
VM activity reached 345% CPU and Node exceeded 100%. Both sides spiked
above 5.5s. The run is inconclusive despite stable hashes and clean stderr.
Another 180s saw competing typechecking and VM work. Keep #823 open.
The execution owner will retry api when quiet, then measure api-parameters
and cli, inspect any valid miss and refresh before an authorized disposition.

After VM load fell and no competing workers appeared at launch, the retry
in 823-api2.json gave +3.636% [−5.857%, +14.086%]. Headless Chrome started
during the run and Python and Node workers overlapped. Batches ranged from
4.16 to 9.77 seconds. This remains inconclusive.

### #826 pending

Bug fix within backlog direction, no public signature changes. Against
13287037, head 0ae4221f5a5baa24d3c21547952987eecca37d50 yielded tree
ea6e50abec92f2876f1ce6a8f39ed9fa731f35b8. See report826.md. Focused
tests passed 94, full pytest and make each passed 4,839 with 6 skipped.
Run 49529039854 passed changes, Ubuntu 3.13 and ci-proof. Web and Windows
do not apply.

Mailbox now gives send at 2–5, CCN 2, message and options, 42 tokens,
then stop at 6. CLI agrees. Bus#Event retains the if, and hash operators
give CCN 1 versus 3 for logical operators. Abstract declarations, anonymous
using, offsets and custom separator tests passed. The library sample went
from 694 to 722 functions without losing existing names, ranges or CCN.
Requests still gives only request as the first name. The local combination
recreated the preparation blobs, passed 95 focused tests and preserved both
reports and the renamed method. Repeat on the real second candidate.

All worker modes were stable. In 826-api.json the interval was −6.573%
[−10.693%, −2.263%], disrupted by Chrome and Node. After the Rust review
ended, two 180s checks showed intermittent Node and Python activity.
Load then fell below 3 with no competing benchmark or browser suite.
The retry in 826-api4.json gave −5.363% [−13.171%, +3.147%]. Three Python
workers reached 96–98% each, Node reached 281% and indexing coincided
with timing spikes. Neither run clears or fails the gate.

### Morning handoff

Master advanced via d0b4863f to d6ae6d968b91c2e36ea1c498ce2490bf59ce8525.
Only planning and feedback files changed, leaving the tested code intact.
The new independent trees are d462e28e52e426ed677580ac3233dd4b5ea2526c
and df60cfaf7bdeb8d098919a5e660c121eebf6367b respectively. All four runs
had stable hashes, correct module roots and empty stderr. No valid miss
to profile. A session record alone advanced master to 1573bcb4, yielding
7223ffdce92bccbfc61cff78364fc7f212d195e8 and
0d4d21eb0a92d9830f546a8e88a019e222ac656d. Keep both slices planned
and both PRs open.

Resume when a sustained quiet window is available. Recheck heads, master,
trees and hosted checks. The execution owner must rerun api, then run
api-parameters and cli serially for each eligible candidate using fresh
result names, monitor826.py and inspect.py. Confirm merge and any required
fork authority before acting. Refresh master and repeat affected checks
after the first landing. Preserve the ignored evidence for resumption.

### December 18 afternoon, resume at slice 1

Master aea5e4263aef4b60d5359484084113876d92e381 added a C/C++ reader fix.
With the same PR heads, the independent trees are
5994704ee911d435007ac86ccfbc5a31690f1019 (#823) and
be28e2ecc1df1ef2e8c7c181e2841fbd28464928 (#826). Both refreshed PR
packets show three successes, the expected web skip and no review threads.
Rebuilt exports under the pm subdirectory of the cache and retained fresh
results under the pm subdirectory of the evidence root. Git evidence
records prefixed pm- hold the commands. Both corpus manifests match.
The 83 Scala observations matched byte for byte on each root, and CLI
output matched after normalizing paths. All nine worker cycles were stable.
Focused tests passed 72/73/94 on master/#823/#826. Full pytest and make
each passed 4,833 on #823 and 4,854 on #826, with six skips each.

Each of three #823 api runs overlapped a headless browser suite. Hashes,
module paths, stderr and batch lengths checked out. All are inconclusive.

| Evidence | Host conditions and retry basis | Paired 95% interval |
| --- | --- | --- |
| 823-api3 | Lower initial load after the morning runs. Browser work started and batches rose to 7.82s. | −4.993% to +1.364% |
| 823-api5 | Waited for headless processes to exit. They returned during timing. | −2.202% to +0.121% |
| 823-api6 | Waited for the parent test job to exit. A new suite started during timing. | −1.964% to +1.775% |

The #826 preflight recorded the recurring suite in all 120 samples from
16:46 to 16:57 Singapore time, with headless Chrome in 101. No #826
measurement started. The execution owner needs a window without competing
suites or sustained load for the six comparisons. On resume recheck
master, heads, checks and host load. Use the morning recipe with both
roots suffixed /pm, timing.py for monitoring, inspect.py for review and
fresh tags. Neither PR has passed or failed the performance gate.

### December 18 evening, both independent comparisons passed

The published heads stayed at 10e11898 and 0ae4221f. Master advanced
to 02018639596b46b510ce8a26b5f9992c151cf4f8 and then
b6a45cb4501b47a8d1a07aebadb90cfe2cd42ac4. The first trees were
d0961cfd2f2c56a960237f6dc28f4d08354f921a and
de4ac6d0e0257c4f0506e4ab811ab9f59209ca4f. The final trees were
e56b52974b1ddaf33cda2d23f1a5aae254e1b09b and
ba036c30c9538dc4cd18ceea1d1dcdece6bf3fc5 respectively. Each comparison
with the afternoon base or corresponding merge showed only planning
changes. Reused the afternoon focused, full pytest and make results.
Fresh PR packets showed no comments or review threads. Both PRs were open,
clean and independently mergeable with changes, Ubuntu 3.13 and ci-proof
green and web correctly skipped.

Used the same Nix environment, pm exports and corpus manifests. Under
`.planning/evidence/scala091/pm/late/`, check.py reproduced every API
observation and CLI row after path normalization. All nine worker checks
passed. Use the late- command records in Git evidence and the paired
command above. Each accepted run retained all 20 pairs, stable production,
input, harness and observation hashes, expected module roots and empty
stderr. No batch was below 3.9 seconds. Positive changes mean slower.

| PR | Mode | Paired change | 95% interval | Local result |
| --- | --- | ---: | ---: | --- |
| #823 | api | +0.395% | −0.854% to +1.659% | 823-api2.json |
| #823 | api-parameters | +1.311% | +0.386% to +2.245% | 823-api-parameters1.json |
| #823 | cli | −0.058% | −0.952% to +0.843% | 823-cli1.json |
| #826 | api | −2.733% | −3.451% to −2.010% | 826-api1.json |
| #826 | api-parameters | −2.513% | −2.979% to −2.045% | 826-api-parameters1.json |
| #826 | cli | +1.226% | +0.548% to +1.909% | 826-cli1.json |

Retained 823-api1.json as inconclusive. Node bursts coincided with
5.79–6.68s outliers against typical 4.1s batches (+1.269% to +9.609%).
Retried once after activity dropped. Across the six accepted runs,
one-minute load at the endpoints ranged from 1.41 to 2.57 on 16 CPUs,
with at least 73% memory free. Occasional Node and indexing activity
left spare capacity. No competing build, suite, benchmark or sustained
pressure appeared. Both unrounded API upper bounds per PR are below 3%.

The small mixed CLI cost for #826 remains below the screening limit.
late-cli-analysis.log shows 751 to 795 Scala functions and 2,075 to
2,119 total functions, with 55 warnings on each side. All 1,480
non-Scala output rows match. The diagnostic cProfile run recorded
81,462 to 92,362 calls in scala.py and 44 additional text output calls.
This is consistent with reporting more Scala methods. It does not
isolate a single cause of the timing difference.

### December 19, #823 merged

The developer authorized both guarded merges and a history-preserving
resolution on the #826 contributor branch, subject to requalification.
After refreshing checks and both revisions, GitHub accepted #823 at exact
head 10e118984dbb9fa0506ca6484dad2bfe5ee9aed3. Merge
9b787973670039bf49a86260d73d5895004944a6 has the expected parents
b6a45cb4 and 10e11898 and the tested tree e56b5297. The only conflict
with #826 is in ScalaReader.generate_tokens. Requalify the reconciled
candidate against this new master before merging.

### December 19, #826 merged

The contributor resolved the same conflict on the fork during local
validation. No fork push was needed. Set aside the independently reviewed
local split and refreshed the packet, tests, observations and all timings
on the contributor's history-preserving merge 105d34165ee9feeef9ab8d34917ebba765642180.
That head combines the same token patterns in one expression. Its auto-merged
tests match d30a8432. We made no reader or test edits to this head.

Master 479a9f3902a08fe27f723b0a88962dc8175f198d differs from 9b787973
only in planning records. Reused the 9b787973 baseline. The 73 baseline
and 95 candidate focused tests passed. Full pytest and make each passed
4,855 with 6 skips. Run 50335305782 passed changes, Ubuntu 3.13 and
ci-proof, with web correctly skipped. The contributor's API, extension
and CLI observations match the reviewed combination on the frozen inputs.
Renamed returns the complete quoted name on lines 2–5 with CCN 2 and
parameters message and options, then stop on 6. Requests and Mailbox
also pass, as do the projection and operator controls.

Under pm/final in the evidence root, final- Git run records and the
original manifest hashes apply. Each run used 20 pairs targeting 4s.
Host samples showed no competing build, suite or benchmark and at least
82% free memory. The minimum batch was 3.97s. Local module paths, hashes,
worker stability and empty stderr checked out.

| Mode | Change | Paired 95% interval | Local result |
| --- | ---: | ---: | --- |
| api | −1.912% | −2.446% to −1.375% | combined-api1.json |
| api-parameters | −1.160% | −1.654% to −0.663% | combined-api-parameters1.json |
| cli | +1.362% | +0.970% to +1.756% | combined-cli1.json |

The CLI reported 2,119 functions versus 2,081, with 55 warnings on
each side and all 1,480 non-Scala rows unchanged. The increase remains
within the screening limit. Both API upper bounds clear the strict limit.
After exact-head and master checks GitHub accepted #826 at
f6eda63243740627eb67c7029337ac15288870ee. Verified both parents and
the tested tree 3b7496743e2cfc478efa5d93237e7378b07d29d3 on master.

## Story obligations

### G1. Quiet timing for #823
Reported: slice 1 — "Performance remains pending after a noisy API run and a three-minute wait for quiet."
Story clause: "A run disrupted by competing work leaves it pending."
Disposition: proved by slice 1: December 18 evening table, 823-api2.json, 823-api-parameters1.json, 823-cli1.json and the corresponding host samples.

### G2. Multiple parameter lists after the backtick fix
Reported: slice 1 — "Renamed now preserves full name and stop but same signature defect."
Story clause: "If both land, the second must preserve both fixes."
Disposition: proved by slice 2: final-combined.log and head826.json match the full quoted name, both parameter lists, CCN, range and following method on the accepted merge tree.

### G3. Quiet timing for #826
Reported: slice 2 — "Both API modes and CLI still need quiet measurements."
Story clause: "Retry inconclusive runs."
Disposition: proved by slice 2: December 18 evening table, 826-api1.json, 826-api-parameters1.json, 826-cli1.json, host samples and late-cli-analysis.log.

## Execution context

The Dashboard start selects Story Branch Mode over the preparation preference
for Trunk Mode. Eimi-chan continues SEED-091#scala-pr-qualification for
dashboard-territory.local-lizard from 709616a8d2fe83988c4d967869a97d521b556e12.
Originating and integration checkout /Users/terryyin/git/lizard,
execution checkout /Users/terryyin/git/lizard/.worktrees/qualify-the-scala-backtick-and-signature-fixes-t,
branch codex/qualify-the-scala-backtick-and-signature-fixes-t.
Claim 13287037cccc6bc77fb90fb6dd0b780d37502ef3 accepted on origin/master
and the origin story branch. Trunk claim CI unobserved by this execution.
GitHub Actions python-app.yml (Python application) on terryyin/lizard's story
branch, coordinator Eimi-5326bad4, Codex cell g44:7, session 76251, PID 86365,
/tmp/dough-ci-501/watch-ajmxgA.
Stopped with zero unread events and process exit confirmed. No increment
was published. Re-arm on resume. Slice clocks paused at 5.0 and 3.7 minutes.

Resumed December 18 at 16:18 on the same checkout and branch. Same GitHub
Actions workflow and coordinator, cell g87:4, session 11520, PID 66689,
/tmp/dough-ci-501/watch-TJWNnd.
Stopped with zero unread events and confirmed exit. No increment published.

Resumed December 18 at 23:15, unchanged execution checkout, branch,
coordinator and workflow. Cell g88:3, session 12605, PID 66967,
/tmp/dough-ci-501/watch-sU0jY6.
Stopped with zero unread events and confirmed exit. The claim and worktree
remain in place. Re-arm on resume before delivery.

Resumed December 19 in the same workspace with the same branch,
coordinator and GitHub workflow. Cell g89:3, session 97306, PID 89470,
/tmp/dough-ci-501/watch-RLtMJz.

## Execution complete

Product advice: Keep current priorities. The Scala corrections preserve the
public API and meet both timing limits. No additional correction identified.

The claim 13287037 and branch increments c856e81e and 7cebb6f4 record
qualification. Product changes are the two verified merges 9b787973 and
f6eda632. Exclude the intervening planning-only claim 479a9f39.
The PRs supplied the changes. Real analyzer and CLI reproductions drove
qualification, with focused analyzer tests for names, signatures, CCN and
boundaries and direct generator tests for the token offsets. No redundant
browser workflow or parallel tokenizer was added. Check the rewritten
backtick assertion during closure, then complete the deferred process review.
