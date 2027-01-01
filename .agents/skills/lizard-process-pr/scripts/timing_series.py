"""Run one series of paired_benchmark.py launches and judge every comparison."""

import argparse
import fcntl
from functools import partial
from itertools import count, product
import json
import os
from pathlib import Path
import subprocess
import sys
import time

from combine_launches import MIN_LAUNCHES, VALID_VERDICTS, combine


BENCHMARK = Path(__file__).resolve().with_name("paired_benchmark.py")
LOAD_LIMIT_PER_CPU = 0.4
WAIT_SECONDS = 30
LOCK_WAIT_SECONDS = 1
LAUNCH_LOAD_SECONDS = 5
SHORT_BATCHES = "inconclusive-short-batches"
RULE = (
    "For each finished launch, in this order: "
    "a 1-minute load average above the load limit during the launch replaces it; "
    "otherwise an error in its report stops the series; "
    "otherwise the verdict " + SHORT_BATCHES + " replaces it; "
    "otherwise the verdict " + " or ".join(VALID_VERDICTS) + " keeps it, "
    "however far its result is from the bound; "
    "otherwise it has no usable verdict and stops the series. "
    "A replacement follows the same rule, and their number has no limit."
)


def launch(lock, comparison, out_path):
    """Start the process that measures the comparison once and writes out_path.

    It holds the lock too, because it can outlive a killed series.
    """
    command = [sys.executable, str(BENCHMARK), "--out", str(out_path)]
    for name in ("baseline", "candidate", "corpus", "workload", "extension"):
        if comparison.get(name) is not None:
            command += ["--" + name, comparison[name]]
    return subprocess.Popen(command, pass_fds=[lock.fileno()])


def machine_load():
    return os.getloadavg()[0]


def say(value):
    """Print one JSON line that a reader of a pipe sees at once."""
    print(json.dumps(value), flush=True)


def take_machine_lock(out):
    """Return the locked file; the lock lasts until every process that has it ends.

    What the file says only tells a waiting series who holds the lock.
    """
    path = Path.home() / ".lizard-timing-series.lock"
    lock = path.open("a", encoding="utf-8", errors="replace")
    for waited in count(0, LOCK_WAIT_SECONDS):
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            break
        except BlockingIOError:
            if waited % WAIT_SECONDS == 0:
                holder = path.read_text(encoding="utf-8", errors="replace")
                say({"waiting_for": "the lock %s" % path, "holder": holder})
            time.sleep(LOCK_WAIT_SECONDS)
    lock.truncate(0)
    lock.write("process %d, evidence in %s" % (os.getpid(), out))
    lock.flush()
    return lock


def wait_until_quiet(load, pause, load_limit):
    """Return the first load at or below the limit, however long that takes."""
    while True:
        reading = load()
        if reading <= load_limit:
            return reading
        say({"waiting_for": "the machine", "load": reading, "load_limit": load_limit})
        pause(WAIT_SECONDS)


def loads_until_ended(process, load):
    """Return the loads read while the launch runs and once when it has ended."""
    loads = []
    try:
        while True:
            try:
                process.wait(timeout=LAUNCH_LOAD_SECONDS)
                return loads + [load()]
            except subprocess.TimeoutExpired:
                loads.append(load())
    except BaseException:  # Ctrl-C too: do not leave the launch running.
        process.kill()
        process.wait()
        raise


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


def decide(report, loads, load_limit):
    """Apply RULE to a finished launch; the result goes into its series entry."""
    if max(loads) > load_limit:
        return {
            "replaced": "the 1-minute load average reached %s, above the limit %s"
            % (max(loads), load_limit)
        }
    if "error" in report:
        return {"stopped": report["error"]}
    verdict = report.get("verdict")
    if verdict == SHORT_BATCHES:
        return {"replaced": "its verdict is " + verdict}
    if verdict in VALID_VERDICTS:
        return {"kept": True}
    return {"stopped": "the launch ended without a usable verdict: %s" % verdict}


def measure(comparison, path, load_limit, launch, load, pause):
    """Launch once on a quiet machine; return the report and its series entry."""
    loads = [wait_until_quiet(load, pause, load_limit)]
    loads += loads_until_ended(launch(comparison, path), load)
    report = read_report(path)
    decision = decide(report, loads, load_limit)
    return report, {"report": str(path), "loads": loads, **decision}


def judge(reports):
    try:
        return combine(reports)
    except ValueError as error:
        return {"passes": False, "error": str(error)}


def judge_every_comparison(kept, out):
    """Write and print each comparison's verdict; return whether all pass."""
    passes = True
    for name, reports in kept.items():
        judged = judge(reports)
        write_json(out / (name + "-combined.json"), judged)
        say({"comparison": name, **judged})
        passes = passes and judged["passes"]
    return passes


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
    for number, comparison in product(range(1, launches + 1), comparisons):
        name = comparison["name"]
        for attempt in count(1):
            path = out / ("%s-%02d-%d.json" % (name, number, attempt))
            report, entry = measure(comparison, path, load_limit, launch, load, pause)
            record["launches"].append(entry)
            if "stopped" in entry:
                record["stopped"] = entry["stopped"]
            write_json(out / "series.json", record)
            if "kept" in entry:
                kept[name].append(report)
                break
            say(entry)
            if "stopped" in entry:
                return 2
    return 0 if judge_every_comparison(kept, out) else 1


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
    out = args.out.resolve()
    lock = take_machine_lock(out)
    return run_series(
        comparisons,
        out,
        args.launches,
        args.load_limit,
        partial(launch, lock),
        machine_load,
        time.sleep,
    )


if __name__ == "__main__":
    sys.exit(main())
