# Performance qualification

Select workloads from the change and its consumers before timing. For the Fabio
cohort, retain the existing complete-cycle contract: every required workload's
paired 95% upper slowdown bound must be **strictly below 3%**, with incremental
and cumulative comparisons. Read that bound from
[several fresh launches](#judge-a-bound-from-fresh-launches), never from one. A different story may specify a different policy;
record it rather than silently generalizing old constraints.

## Reuse the runner

`scripts/paired_benchmark.py` generalizes the Fabio cohort `paired.py` protocol
(`git show ad1f9aa1:docs/reviews/fabio-malpezzi-20261027/paired.py`).
It does not edit historical evidence or decide whether the candidate is correct.
Run semantic regressions first; a stable wrong output is still wrong.
The runner uses POSIX pipes and host-load observations; run it in the project's
Nix environment on Linux or macOS.

Prepare independent baseline/candidate source checkouts and a fixed directory
containing only source inputs. Historical corpora can be reconstructed with the
cohort README and manifests from that revision. Keep outputs outside that directory, in
uncommitted [local evidence](../SKILL.md#keep-evidence-local).

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline /absolute/target --candidate /absolute/candidate \
  --corpus /absolute/frozen-corpus --workload api-parameters \
  --out /absolute/checkout/.planning/evidence/pr-123/api-parameters.json
```

Modes: `api` analyzes preloaded sources, `api-parameters` also consumes public
parameter names/counts, `cli` runs the actual CLI on the fixed corpus. Supply
`--extension ns` when that extension is affected. The same extension selection
applies to both sides. CLI intentionally includes process/import/discovery cost;
API intentionally excludes setup and source reads. Neither replaces the other.

Default: 20 alternating
pairs, batches calibrated to 1.2 seconds; measured batches shorter than one second
are inconclusive. More than 20 pairs uses the conservative t(19) multiplier.
Do not reduce the minimum to make a marginal result pass.

The helper records revisions, source/corpus/harness hashes, literal commands,
interpreter, load observations, module paths, stable pre/post observation hashes,
every duration, medians, standard deviations and paired log-ratio interval. It
checks inputs again after timing. Production hashes cover `lizard.py`,
`lizard_core/`, `lizard_languages/` and `lizard_ext/` Python files; if a PR affects
other runtime inputs, extend the measurement contract before relying on it.

API observation hashes include filename, function names, boundaries, NLOC, CCN,
token counts, parameters and counts. CLI hashes retain actual path-bearing output.
Baseline and candidate outputs may differ intentionally; only each side's own
pre/post stability is checked. Keep the expected-result proof separately.

## Judge a bound from fresh launches

Speed shifts between worker launches, and one launch's interval leaves that
shift out. In December 2026 the same comparison gave [-1.91%, 0.20%] and then
[3.69%, 4.51%]. More pairs or longer batches in one launch do not help. One
launch is a screening result, whether it passes or misses.

1. Before the first launch, write down the comparisons and the launch count: 12
   each, or more. Add no launches afterwards.
2. Run every launch as a new `paired_benchmark.py` process with its own `--out`,
   using the default 20 pairs and 1.2 seconds. Allow about a minute each. With
   several comparisons, rotate through them so that drift in the host reaches
   all of them.
3. Keep every launch. Replace one only when its own report is invalid or a
   competing load was recorded during it, never because of its result.
4. Combine them:

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/combine_launches.py \
  /absolute/checkout/.planning/evidence/pr-123/api-parameters-*.json
```

It takes each launch's mean log ratio as one observation and forms the 95%
interval with t(11). It refuses fewer than 12 launches, invalid ones and
launches of different comparisons.

| Combined interval | Verdict |
| --- | --- |
| Upper bound below the limit | `passes` |
| Upper bound at or above the limit, lower bound above 0 | `confirmed-slowdown` |
| Upper bound at or above the limit, lower bound 0 or less | `inconclusive`; the gate stays pending |

An older single-launch verdict near the limit, pass or miss, needs this before
it can be relied on again. `passes` means below the limit, not free.

## Read one launch

The summary is one JSON object. Full evidence is on disk. `passes` is only this
measurement's numerical gate, not review approval or CI clearance. Errors retain
partial observations and return nonzero. Output files are never overwritten.

## Apply evidence without repeating work

- Freeze target/head and, for a cohort, its initial accepted-set baseline. Run
  candidate vs current target, then candidate vs initial baseline where required.
- Include all report/authored cases, nearby controls and shared consumers. Use an
  explicit broad frozen source corpus for CLI. Do not time only the changed syntax.
- Run one heavy comparison at a time, in one Nix environment. Inspect host load
  before launch; do not terminate unrelated user work to obtain a quiet machine.
- A confirmed slowdown does not establish causality. Profile
  the valid candidate to identify likely owners; profiling is not another gate.
- Keep earlier runs, including failures. Choose any quieter retry of a whole
  comparison before it starts and record the reason; do not discard unfavorable
  pairs or launches.
- Reuse a result when production bytes, corpus, harness, interpreter/options,
  expected promises and consumers remain compatible. A head changing only owned
  acceptance notes can preserve timing; a changed consumer or dependency cannot
  be waved through merely because the head's diff looks small.
- Resolve every applicable affected gate before merge. Refresh current hosted CI
  on the exact final head independently of these local measurements.
