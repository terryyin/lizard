"""Shared input, scripted collaborators and evidence readers of the series tests."""

from itertools import chain, repeat
import json
import os
import subprocess
import sys

import pytest


if os.name == "nt":  # Importing this module skips the importing test file.
    pytest.skip("the timing series runner is POSIX only", allow_module_level=True)

from .test_pr_processing_skill import (  # noqa: E402
    SCRIPTS,
    launch as launch_report,
    load_helper,
)

sys.path.insert(0, str(SCRIPTS))  # The runner imports its sibling scripts.
timing_series = load_helper("timing_series")
evaluate = load_helper("paired_benchmark").evaluate
LOAD_LIMIT = 6.4


def comparison(name, **changes):
    return {
        "name": name,
        "baseline": "/old",
        "candidate": "/new",
        "corpus": "/corpus",
        "workload": "api",
        **changes,
    }


def read(path):
    return json.loads(path.read_text())


def series_record(out):
    return read(out / "series.json")


def measured(ratio, batch_seconds=2, **changes):
    """The report of a launch, with the verdict that its measurements earn."""
    pair = {"baseline": batch_seconds, "candidate": batch_seconds * ratio}
    raw = [pair] * 20
    verdict = evaluate(raw)["verdict"]
    return launch_report(ratio, raw=raw, verdict=verdict, **changes)


class RunningLaunch:
    """A benchmark process whose time passes only while the series waits for it."""

    def __init__(self, seconds, finish):
        self.seconds = seconds
        self.finish = finish

    def wait(self, timeout):
        if self.seconds > timeout:
            self.seconds -= timeout
            raise subprocess.TimeoutExpired("benchmark", timeout)
        self.finish()


class Benchmark:
    """Stands in for paired_benchmark.py: each launch writes its next report."""

    def __init__(self, seconds=0, **reports):
        self.seconds = seconds
        self.reports = {name: iter(series) for name, series in reports.items()}
        self.launched = []

    def __call__(self, comparison, out_path):
        self.launched.append(out_path)
        report = json.dumps(next(self.reports[comparison["name"]]))
        return RunningLaunch(self.seconds, lambda: out_path.write_text(report))


class Machine:
    """A scripted 1-minute load; its last reading repeats, and pauses take no time."""

    def __init__(self, *readings):
        self.readings = list(readings)
        self.last_read = None
        self.paused = []
        self.loads_at_launch = []

    def load(self):
        self.last_read = self.readings[0]
        if len(self.readings) > 1:
            self.readings.pop(0)
        return self.last_read

    def pause(self, seconds):
        self.paused.append(seconds)


def run_series(out, launch, names=("api", "cli"), machine=None):
    machine = machine or Machine(0)
    return timing_series.run_series(
        [comparison(name) for name in names],
        out,
        12,
        LOAD_LIMIT,
        launch,
        machine.load,
        machine.pause,
    )


def run_on(machine, out, *first_reports, seconds=0):
    """Run one comparison, whose launches pass after the first reports.

    The machine notes the load last read at each launch.
    """
    reports = chain(first_reports, repeat(measured(1)))
    benchmark = Benchmark(seconds, api=reports)

    def launch(comparison, out_path):
        machine.loads_at_launch.append(machine.last_read)
        return benchmark(comparison, out_path)

    return run_series(out, launch, names=["api"], machine=machine)


def printed(capsys, key):
    """The printed lines that carry the key."""
    lines = [json.loads(line) for line in capsys.readouterr().out.splitlines()]
    return [line for line in lines if key in line]
