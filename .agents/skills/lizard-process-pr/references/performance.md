# Performance qualification

Select workloads from the change and its consumers before timing. For the Fabio
cohort, retain the existing complete-cycle contract: every required workload's
paired 95% upper slowdown bound must be **strictly below 3%**, with incremental
and cumulative comparisons. Read that bound from
[several fresh launches](#judge-a-bound-from-fresh-launches), never from one. A different story may specify a different policy;
record it rather than silently generalizing old constraints.

## Run one launch

`scripts/paired_benchmark.py` runs one launch. It generalizes the Fabio cohort
`paired.py` protocol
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

1. Before starting, decide the comparisons and the launch count: 12 each, or
   more with `--launches`. Add no launches afterwards. List the comparisons in a
   JSON file. Each takes the `paired_benchmark.py` options shown here and no
   others. `extension` is optional, and each `name` is unique and starts the file
   names of its reports:

```json
[
  {
    "name": "incremental",
    "baseline": "/absolute/target",
    "candidate": "/absolute/candidate",
    "corpus": "/absolute/frozen-corpus",
    "workload": "api-parameters"
  },
  {
    "name": "cumulative-ns",
    "baseline": "/absolute/initial-baseline",
    "candidate": "/absolute/candidate",
    "corpus": "/absolute/frozen-corpus",
    "workload": "api",
    "extension": "ns"
  }
]
```

2. Run the series into a new directory. Leave the checkouts, corpus and scripts
   unchanged until it ends. Allow about a minute for each launch, and longer when
   the machine is busy:

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/timing_series.py \
  --comparisons /absolute/checkout/.planning/evidence/pr-123/comparisons.json \
  --out /absolute/checkout/.planning/evidence/pr-123/series-1
```

The command does the rest:

- It runs one series at a time on the machine, and rotates through the
  comparisons so that drift in the host reaches all of them.
- It starts a launch only when the 1-minute load average is at or below
  `--load-limit`, and waits for that without a time limit.
- While it waits for another series or for the machine, it says which:

  ```text
  {"waiting_for": "the lock /home/me/.lizard-timing-series.lock", "holder": "process 4242, evidence in /absolute/other-series"}
  {"waiting_for": "the machine", "load": 9.1, "load_limit": 6.4}
  ```

- It replaces a launch only when the load passed the limit during it or its
  batches were too short, never because of its result.
- It judges every comparison, prints each verdict and writes it to
  `<name>-combined.json`.

`series.json` in that directory holds the comparisons, launch count, load limit
and replacement rule, then every launch with its report, load readings and
whether it was kept or why it was replaced.

| Exit code | Meaning |
| --- | --- |
| 0 | Every comparison passes |
| 1 | The series is complete and at least one comparison does not pass |
| 2 | The arguments were refused, or a launch failed and stopped the series; the reason is printed |

A stopped or interrupted series is not resumed. Start again in a new directory.

Each launch's mean log ratio is one observation, and the 95% interval uses t(11):

| Combined interval | Verdict |
| --- | --- |
| Upper bound below the limit | `passes` |
| Upper bound at or above the limit, lower bound above 0 | `confirmed-slowdown` |
| Upper bound at or above the limit, lower bound 0 or less | `inconclusive`; the gate stays pending |

An older single-launch verdict near the limit, pass or miss, needs a series
before it can be relied on again. `passes` means below the limit, not free.

To judge launches that already exist, or a series against another limit with
`--limit-pct`, pass every valid report of one comparison to
`combine_launches.py`, whatever its result. From a series, pass only the
reports marked `kept` in `series.json`.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/combine_launches.py \
  /absolute/checkout/.planning/evidence/pr-123/api-parameters-*.json
```

It refuses fewer than 12 launches, invalid ones and launches of different
comparisons.

## Read one launch

The summary is one JSON object. Full evidence is on disk. `passes` is only this
measurement's numerical gate, not review approval or CI clearance. Errors retain
partial observations and return nonzero. Output files are never overwritten.

## Apply evidence without repeating work

- Freeze target/head and, for a cohort, its initial accepted-set baseline. Run
  candidate vs current target, then candidate vs initial baseline where required.
- Include all report/authored cases, nearby controls and shared consumers. Use an
  explicit broad frozen source corpus for CLI. Do not time only the changed syntax.
- Use one Nix environment, and do not terminate unrelated user work to obtain a
  quiet machine.
- A confirmed slowdown does not establish causality. Profile
  the valid candidate to identify likely owners; profiling is not another gate.
- Keep earlier series, including failed and stopped ones. Decide on any repeat of
  a whole series before it starts and record the reason.
- Reuse a result when production bytes, corpus, harness, interpreter/options,
  expected promises and consumers remain compatible. A head changing only owned
  acceptance notes can preserve timing; a changed consumer or dependency cannot
  be waved through merely because the head's diff looks small.
- Resolve every applicable affected gate before merge. Refresh current hosted CI
  on the exact final head independently of these local measurements.
