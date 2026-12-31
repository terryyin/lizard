"""A whole timing series with scripted launches; its verdicts are really calculated."""

import json
import sys

import pytest

from .test_pr_processing_skill import SCRIPTS, launch as launch_report, load_helper
from .timing_series_helpers import comparison, read, series_record


sys.path.insert(0, str(SCRIPTS))  # The runner imports its sibling scripts.
timing_series = load_helper("timing_series")
evaluate = load_helper("paired_benchmark").evaluate
LOAD_LIMIT = 6.4


def measured(ratio, **changes):
    """The report of a valid launch, with the verdict its ratio earns."""
    raw = [{"baseline": 2, "candidate": 2 * ratio}] * 20
    return launch_report(ratio, verdict=evaluate(raw)["verdict"], **changes)


class Benchmark:
    """Stands in for paired_benchmark.py: each launch writes its next report."""

    def __init__(self, **reports):
        self.reports = {name: iter(series) for name, series in reports.items()}
        self.launched = []

    def __call__(self, comparison, out_path):
        self.launched.append(out_path)
        out_path.write_text(json.dumps(next(self.reports[comparison["name"]])))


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


def run_on(machine, out, load_after_launch=()):
    """Run one comparison; the machine notes the load last read at each launch."""
    benchmark = Benchmark(api=[measured(1)] * 12)

    def launch(comparison, out_path):
        machine.loads_at_launch.append(machine.last_read)
        benchmark(comparison, out_path)
        if load_after_launch:
            machine.readings = list(load_after_launch)

    run_series(out, launch, names=["api"], machine=machine)


def printed(capsys, key):
    """The printed lines that carry the key."""
    lines = [json.loads(line) for line in capsys.readouterr().out.splitlines()]
    return [line for line in lines if key in line]


def printed_verdicts(capsys):
    lines = printed(capsys, "comparison")
    return {line["comparison"]: line.get("verdict") for line in lines}


def test_the_terms_are_recorded_before_the_first_launch_and_never_change(tmp_path):
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1)] * 12, cli=[measured(1)] * 12)
    seen = []

    def launch(comparison, out_path):
        seen.append(series_record(out))
        benchmark(comparison, out_path)

    run_series(out, launch)
    before, after = seen[0], series_record(out)
    assert before.pop("launches") == []
    after.pop("launches")
    assert before == {
        "comparisons": [comparison("api"), comparison("cli")],
        "launches_per_comparison": 12,
        "load_limit": LOAD_LIMIT,
        "rule": timing_series.RULE,
    }
    assert after == before


def test_launches_rotate_through_the_comparisons_with_a_report_each(tmp_path):
    benchmark = Benchmark(api=[measured(1)] * 12, cli=[measured(1)] * 12)
    run_series(tmp_path / "series", benchmark)
    assert benchmark.launched == [
        tmp_path / "series" / ("%s-%02d-1.json" % (name, number))
        for number in range(1, 13)
        for name in ("api", "cli")
    ]


def test_a_launch_that_misses_the_bound_is_kept_and_the_series_goes_on(tmp_path):
    missed = measured(1.05)
    assert missed["verdict"] == "bound-not-met"
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1)] * 2 + [missed] + [measured(1)] * 9)
    run_series(out, benchmark, names=["api"])
    entries = series_record(out)["launches"]
    assert [(entry["report"], entry["kept"]) for entry in entries] == [
        (str(path), True) for path in benchmark.launched
    ]
    changes = read(out / "api-combined.json")["launch_changes_pct"]
    assert changes == pytest.approx([0] * 2 + [5] + [0] * 9)


def test_every_comparison_is_judged_after_one_is_slower(tmp_path, capsys):
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1.05)] * 12, cli=[measured(1)] * 12)
    assert run_series(out, benchmark) == 1
    verdicts = {"api": "confirmed-slowdown", "cli": "passes"}
    assert printed_verdicts(capsys) == verdicts
    for name, verdict in verdicts.items():
        assert read(out / (name + "-combined.json"))["verdict"] == verdict


def test_every_comparison_is_judged_after_one_has_no_verdict(tmp_path, capsys):
    changed = measured(1, corpus={"files": {"b.py": "1"}})
    benchmark = Benchmark(api=[measured(1)] * 11 + [changed], cli=[measured(1)] * 12)
    assert run_series(tmp_path / "series", benchmark) == 1
    assert printed_verdicts(capsys) == {"api": None, "cli": "passes"}
    combined = read(tmp_path / "series" / "api-combined.json")
    assert "different comparisons" in combined["error"]


def test_a_series_succeeds_when_every_comparison_passes(tmp_path):
    benchmark = Benchmark(api=[measured(1)] * 12, cli=[measured(1.01)] * 12)
    assert run_series(tmp_path / "series", benchmark) == 0


def test_no_launch_starts_on_a_busy_machine_however_long_it_waits(tmp_path):
    a_week_of_half_minutes = 7 * 24 * 60 * 2
    machine = Machine(*[6.5] * a_week_of_half_minutes, 6.3)
    run_on(machine, tmp_path / "series")
    assert machine.loads_at_launch == [6.3] * 12


def test_every_later_launch_waits_for_the_machine_too(tmp_path):
    machine = Machine(1)
    run_on(machine, tmp_path / "series", load_after_launch=[9, 8, 2])
    assert machine.loads_at_launch == [1] + [2] * 11


def test_a_load_at_the_limit_is_quiet(tmp_path):
    machine = Machine(LOAD_LIMIT, 0)
    run_on(machine, tmp_path / "series")
    assert machine.loads_at_launch[0] == LOAD_LIMIT


def test_waiting_names_the_machine_its_load_and_the_limit(tmp_path, capsys):
    run_on(Machine(7.25, 6.5, 1), tmp_path / "series")
    assert printed(capsys, "waiting_for") == [
        {"waiting_for": "the machine", "load": load, "load_limit": LOAD_LIMIT}
        for load in (7.25, 6.5)
    ]


def test_waiting_prints_about_one_line_per_half_minute(tmp_path, capsys):
    machine = Machine(*[9] * 100, 1)
    run_on(machine, tmp_path / "series")
    seconds_per_line = sum(machine.paused) / len(printed(capsys, "waiting_for"))
    assert 30 <= seconds_per_line <= 60


def test_each_launch_records_the_load_read_just_before_it(tmp_path):
    out = tmp_path / "series"
    run_on(Machine(9, 1), out, load_after_launch=[8, 2])
    entries = series_record(out)["launches"]
    assert [entry["loads"][0] for entry in entries] == [1] + [2] * 11
