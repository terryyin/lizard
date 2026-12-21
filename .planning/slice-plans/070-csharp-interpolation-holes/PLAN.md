# Accept the C# interpolation fix

**Identity:** SEED-091#pr-667-csharp-interpolation

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-667-csharp-interpolation)
and [PR #667](https://github.com/terryyin/lizard/pull/667) at
`566b1598478a34dd2dc386158a960429a0c9e81f`.

## Goal and scope

Decide PR #667 on its current head. C# users should get complete methods and
consistent counts around interpolated strings, at a cost below 3%. The head
meets the story's behavior as it stands, so no correction is planned. Recovery
from unterminated strings and new C# counting rules are out.

## Current decisions

- Accept the contributor's head if slice 1 passes. It fits the near-future
  direction: it fixes existing metrics and changes no external signature.
- Keep its design. One explicit stack finds the literals, and the shared
  `tokens_in_span` still tokenizes code, as the reader's other spans do. Hole
  tokens reach the metrics but skip the two declaration states, so they cannot
  open or close a function.
- `CSharpReader.__call__` replaces the shared loop and drops its
  `process_token` hook and its `self.context = reader.context` line. No C#
  class overrides the hook, and the full suite passes.
- The merge takes `lizard_languages/csharp.py` from 282 to 424 lines.
  Accepting the contributor's head needs no owned edit there. If a correction
  does, first move the literal scan (`_CODE_UNITS` to `_read_format`) unchanged
  to its own module, as `swift_literals.py` does for Swift. Keep `CSharpReader`
  and its registration in place. `testCsharp.py` is the preserved proof.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 20 under Nix Python 3.9.11 on an Apple M4 Max, in
`git archive` exports of master `f74ce68a` and of merge tree `d95cf68b`
(`git merge-tree --write-tree f74ce68a 566b1598`, no conflicts).

| Consuming operation | Result |
| --- | --- |
| `analyze_file.analyze_source_code('a.cs', source)` on the seed's examples | All as the seed states on the merge, and 5,000 nested levels also keep both methods. On master `Join` is 3–9, `Count` is missing and `H` has CCN 1. |
| The same call on 31 further return expressions: raw, verbatim, alignment, `global::`, `'}'`, comments, lambdas, unterminated | The merge keeps the next method in all 29 terminated cases. The two unterminated ones read as on master. |
| `FileAnalyzer` with `nd` and `cognitive` on four conditionals written inside and outside a hole | CCN, nesting and cognitive complexity are equal in each pair. |
| `analyze_file` with `ns`, `nd` and `cognitive` on 10,414 files of Dapper, Newtonsoft.Json, Polly, command-line-api, EF Core and Jellyfin | No errors. 99,094 functions become 99,188. Boundaries change in 7 files, and every listed change gives back methods that master swallowed or cut short. CCN rises in 63 other functions and falls in none. Files without `$"` or `$@"` do not change. One cognitive score drops, from 3 to 2, where master took a quoted `?` for a third conditional. |
| `python -m pytest` and `make` on the merge | 4,916 passed, 6 skipped. `make` exits 0. |
| `gh pr view 667` | Open, mergeable, maintainer edits allowed, checks pass with web skipped. |

**The cost, before slice 1.** No usable local measurement exists. The launches on
December 20 ran beside other sessions' benchmarks and test suites, and gave
intervals 9 to 17 points wide. Four quieter reruns failed at setup. The
contributor measured this same head merged into master `1573bcb4` on Python
3.13.15, over 67 C# files:

| Workload | Contributor's 95% interval |
| --- | --- |
| `api` with `cognitive`, 140 pairs | +0.68% to +1.69% |
| `api` with `nd`, 20 pairs | +0.33% to +1.56% |
| `api`, 20 pairs | −3.06% to +0.60% |
| `cli` on 52 JS, TS and Python files, 20 pairs | −0.61% to +0.70% |

These suggest the bound holds. They do not settle it: they use another
interpreter and an older master, and they are not 12 fresh launches. Slice 1
settles it before anything depends on it.

## Ordered slices

### 1. Show that C# analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the PR merged with current master, when Lizard analyzes C#
through the API or a mixed tree through the CLI, the paired 95% upper slowdown
bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 2 does not
start. Profile the merge, and either correct the owner of the cost or leave the
PR open with the figures.

1. Refresh the PR head, discussion, checks and master. If `lizard.py`,
   `lizard_core/`, `lizard_languages/`, `lizard_ext/` and the C# tests in the
   new merge match the trees above, reuse the table's results. Otherwise repeat
   what the change affects.
2. Freeze three corpora. Ordinary: `Dapper/` from Dapper, `Src/Newtonsoft.Json`
   and Polly's `src/`. Interpolation-heavy: the files with `$"` or `$@"` in
   command-line-api, Jellyfin and Polly's `src/`. Mixed: both of these plus
   Lizard's own packages. Keep only `.cs` and `.py` files, because the runner
   stops on anything that is not UTF-8.
3. Run 12 fresh launches of each comparison against current master, in
   rotation, with a new `--out` each. A leftover `.stderr.log` beside an
   `--out` stops that launch at setup.

| Corpus | Workload |
| --- | --- |
| Ordinary | `api` |
| Interpolation-heavy | `api --seconds 2` |
| Interpolation-heavy | `api --extension cognitive` |
| Mixed | `cli --seconds 4` |

Proof: `combine_launches.py` reports `passes` for each of the four comparisons
under the [performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 48 launches
of one to two minutes each. Check with `uptime` and `pmset -g batt`, and check
for other Lizard sessions: #703 and #858 also need this host for timing. On a
busy host, defer this slice.

#### Result: one bound missed, cost accepted by the developer

Measured December 20 and 21 on the merge of the unchanged head with master
`c122a084` (tree `aa217c17`). 12 launches per comparison, 95% intervals:

| Comparison | Cloud: Linux Xeon, Python 3.13.18 | Laptop: M4 Max, Python 3.9.11 |
| --- | --- | --- |
| Ordinary `api` | −3.42% to −2.04%, passes | −3.30% to −1.70%, passes |
| Interpolation-heavy `api` | −0.77% to +1.42%, passes | −1.87% to −0.28%, passes |
| Interpolation-heavy `cognitive` | **+0.93% to +3.47%, confirmed slowdown** | −1.65% to +0.00%, passes |
| Mixed `cli` | −1.46% to −0.20%, passes | 11 of 12 valid launches, no verdict |

- The cloud machine was idle and all 48 launches were valid the first time.
  The laptop was shared, and disturbed launches were replaced by a rule fixed
  beforehand. Its passes do not override the cloud result.
- Cause not found. On Python 3.13 the merge retires 0.6% to 1% fewer
  instructions than master on the failing workload, yet took 0.9% more CPU
  cycles in one local check.
- No correction is proposed. Joining line comments in the literal scan, and
  finding literals while tokenizing instead of in a separate scan, both kept
  the token stream identical on 10,414 files. Neither lowered the count.
- Correctness still holds on master `dd4ba903` (tree `31714128`): 4,955 passed,
  6 skipped, `make` exits 0, and the seed's examples read as stated. The
  corpus comparison on `c122a084` gives the same function counts as above.

Decision, December 21: the developer accepted this cost and authorized the
merge, as recorded in the story.

### 2. Report C# methods and decisions around interpolated strings

Type: Behavior

Status: done

Behavior: When a C# method holds an interpolated string, Lizard on master
reports the method, its decisions inside the holes and the methods after it.
PR #667 is merged, or stays open with a reproducible reason.

1. Review the complete diff against the current decisions. A confirmed defect
   gets a failing example and a small correction on the contributor's branch if
   it fits this slice, and production changes reopen slice 1. Otherwise the PR
   stays open with a linked correction.
2. Run the full checks below on the final merge. Merge with the exact head SHA
   as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: the seed's key examples on the merged revision and the contributed C#
tests. They discriminate: on master `Count` is missing and `H` has CCN 1.

#### Result: merged

- The complete diff review found no defect. Tests are only added.
- Head `566b1598` merged December 21 as `f918761c`, with the exact head as
  guard and the PR's required checks green. Its tree `31714128` is the one
  that passed the full suite and `make`.
- On updated master, `analyze_file` gives the results of all the seed's key
  examples, including both methods around 550 nested levels.
- No comment was posted on the PR.

## Story obligations

### G1. The cognitive workload misses the 3% bound
Reported: slice 1 — "Interpolation-heavy cognitive: +0.93% to +3.47%, confirmed slowdown."
Story clause: "needs a paired 95% upper slowdown bound strictly below 3%"
Disposition: owner changed "the developer accepted the measured cost of `-Ecognitive` on interpolation-heavy files, +0.93% to +3.47%, for PR #667"

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testCsharp.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process. Reuse the results above while the merge tree is unchanged.

## Plan review

Slice-plan refinement was not needed: one measurement, then one PR decision,
each with its own proof. The only remaining concern is the open cost premise,
which slice 1
measured and the developer settled.

## Execution complete

Product advice: no change. Accepting the contributor's head met the story's
goal, and the developer accepted the one missed bound. No correction is
needed. The cause of the cost on Python 3.13 is unknown, and a next attempt
would need a new lead.
