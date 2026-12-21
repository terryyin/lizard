"""Judge one comparison from several fresh launches of paired_benchmark.py."""

import argparse
import json
import math
from pathlib import Path
import statistics
import sys


MIN_LAUNCHES = 12
# t(11), conservative for a two-sided 95% interval with >=12 launches.
T_MULTIPLIER = 2.201
VALID_VERDICTS = ("passes", "bound-not-met")


def comparison(report):
    """Everything that must match for launches to repeat one measurement."""
    return {
        "sources": [source["files"] for source in report["sources"]],
        "corpus": report["corpus"]["files"],
        "harness": sorted(report["harness"].values()),
        "outputs": [worker["observation_sha256"] for worker in report["workers"]],
        **{key: report[key] for key in ("python", "host", "workload", "extension")},
    }


def combine(reports, limit=3.0):
    """Use each launch's mean log ratio as one observation."""
    if len(reports) < MIN_LAUNCHES:
        raise ValueError("at least %d launches required" % MIN_LAUNCHES)
    for report in reports:
        if report["verdict"] not in VALID_VERDICTS:
            raise ValueError("invalid launch: " + report["verdict"])
    if any(comparison(r) != comparison(reports[0]) for r in reports[1:]):
        raise ValueError("launches measure different comparisons")
    means = [
        statistics.mean(
            math.log(pair["candidate"] / pair["baseline"]) for pair in report["raw"]
        )
        for report in reports
    ]
    mean = statistics.mean(means)
    margin = T_MULTIPLIER * statistics.stdev(means) / math.sqrt(len(means))
    if mean + margin < math.log1p(limit / 100):
        verdict = "passes"
    elif mean - margin > 0:
        verdict = "confirmed-slowdown"
    else:
        verdict = "inconclusive"
    return {
        "verdict": verdict,
        "passes": verdict == "passes",
        "launches": len(means),
        "change_pct": math.expm1(mean) * 100,
        "launch_95pct_ci": [math.expm1(mean + s * margin) * 100 for s in (-1, 1)],
        "launch_changes_pct": [math.expm1(value) * 100 for value in means],
        "limit_pct": limit,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("results", nargs="+", type=Path, help="every launch's --out")
    parser.add_argument("--limit-pct", type=float, default=3.0)
    args = parser.parse_args()
    if not math.isfinite(args.limit_pct) or args.limit_pct <= 0:
        parser.error("limit must be finite and positive")
    paths = {path.resolve() for path in args.results}
    if len(paths) != len(args.results):
        parser.error("each launch counts once")
    try:
        summary = combine(
            [json.loads(path.read_text()) for path in args.results], args.limit_pct
        )
    except (ValueError, KeyError, OSError) as error:
        summary = {"passes": False, "error": str(error) or repr(error)}
    print(json.dumps(summary))
    return 0 if summary["passes"] else 1


if __name__ == "__main__":
    sys.exit(main())
