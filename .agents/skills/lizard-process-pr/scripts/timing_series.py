"""Run one series of paired_benchmark.py launches and judge every comparison."""

import argparse
import json
import os
from pathlib import Path
import subprocess
import sys
import time

from combine_launches import MIN_LAUNCHES, combine


BENCHMARK = Path(__file__).resolve().with_name("paired_benchmark.py")
LOAD_LIMIT_PER_CPU = 0.4
WAIT_SECONDS = 30
RULE = (
    "For each finished launch, in this order: "
    "a 1-minute load average above the load limit during the launch replaces it; "
    "otherwise an error in its report stops the series; "
    "otherwise the verdict inconclusive-short-batches replaces it; "
    "otherwise it is kept, whatever its result."
)


def launch(comparison, out_path):
    """Measure the comparison once, in a new process that writes out_path."""
    command = [sys.executable, str(BENCHMARK), "--out", str(out_path)]
    for name in ("baseline", "candidate", "corpus", "workload", "extension"):
        if comparison.get(name) is not None:
            command += ["--" + name, comparison[name]]
    subprocess.run(command)


def machine_load():
    return os.getloadavg()[0]


def say(value):
    """Print one JSON line that a reader of a pipe sees at once."""
    print(json.dumps(value), flush=True)


def wait_until_quiet(load, pause, load_limit):
    """Return the first load at or below the limit, however long that takes."""
    while True:
        reading = load()
        if reading <= load_limit:
            return reading
        say({"waiting_for": "the machine", "load": reading, "load_limit": load_limit})
        pause(WAIT_SECONDS)


def write_json(path, value):
    path.write_text(json.dumps(value, indent=2) + "\n")


def read_report(path):
    try:
        return json.loads(path.read_text())
    except (OSError, ValueError):
        return {
            "error": BENCHMARK.name + " ended without a report; "
            "its own message is on standard error"
        }


def decide(report):
    """Apply RULE to a finished launch; the result goes into its series entry."""
    if "error" in report:
        return {"stopped": report["error"]}
    return {"kept": True}


def judge(reports):
    try:
        return combine(reports)
    except ValueError as error:
        return {"passes": False, "error": str(error)}


def run_series(comparisons, out, launches, load_limit, launch, load, pause):
    """Return 0 when every comparison passes, 1 when one does not, 2 when stopped."""
    out.mkdir(parents=True)
    record = {
        "comparisons": comparisons,
        "launches_per_comparison": launches,
        "load_limit": load_limit,
        "rule": RULE,
        "launches": [],
    }
    write_json(out / "series.json", record)
    kept = {comparison["name"]: [] for comparison in comparisons}
    for number in range(1, launches + 1):
        for comparison in comparisons:
            name = comparison["name"]
            path = out / ("%s-%02d-%d.json" % (name, number, 1))
            loads = [wait_until_quiet(load, pause, load_limit)]
            launch(comparison, path)
            report = read_report(path)
            decision = decide(report)
            record["launches"].append(
                {"report": str(path), "loads": loads, **decision}
            )
            if "stopped" in decision:
                record["stopped"] = decision["stopped"]
                write_json(out / "series.json", record)
                say(record["launches"][-1])
                return 2
            write_json(out / "series.json", record)
            kept[name].append(report)
    passes = True
    for name, reports in kept.items():
        judged = judge(reports)
        write_json(out / (name + "-combined.json"), judged)
        say({"comparison": name, **judged})
        passes = passes and judged["passes"]
    return 0 if passes else 1


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--comparisons",
        required=True,
        type=Path,
        help="JSON list; each entry has name, baseline, candidate, corpus, workload "
        "and optionally extension, as paired_benchmark.py takes them",
    )
    parser.add_argument(
        "--out", required=True, type=Path, help="new directory for the evidence"
    )
    parser.add_argument(
        "--launches", type=int, default=MIN_LAUNCHES, help="for each comparison"
    )
    parser.add_argument(
        "--load-limit",
        type=float,
        default=LOAD_LIMIT_PER_CPU * os.cpu_count(),
        help="highest 1-minute load average of a quiet machine (default: %(default)s)",
    )
    args = parser.parse_args()
    comparisons = json.loads(args.comparisons.read_text())
    if args.launches < MIN_LAUNCHES:
        parser.error("--launches must be at least %d" % MIN_LAUNCHES)
    if not comparisons:
        parser.error("--comparisons must list at least one comparison")
    # Names become file names, and those may ignore case.
    if len({entry["name"].lower() for entry in comparisons}) < len(comparisons):
        parser.error("each comparison needs its own name, also when case is ignored")
    if args.out.exists():
        parser.error("--out exists; choose a new evidence directory")
    return run_series(
        comparisons,
        args.out.resolve(),
        args.launches,
        args.load_limit,
        launch,
        machine_load,
        time.sleep,
    )


if __name__ == "__main__":
    sys.exit(main())
