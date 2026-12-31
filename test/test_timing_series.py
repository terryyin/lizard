"""A whole timing series with scripted launches; its verdicts are really calculated."""

import json
import sys

import pytest

from .test_pr_processing_skill import SCRIPTS, launch as launch_report, load_helper
from .timing_series_helpers import comparison, read, series_record


sys.path.insert(0, str(SCRIPTS))  # The runner imports its sibling scripts.
timing_series = load_helper("timing_series")
evaluate = load_helper("paired_benchmark").evaluate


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


def run_series(out, launch, names=("api", "cli")):
    return timing_series.run_series(
        [comparison(name) for name in names], out, 12, 6.4, launch
    )


def printed_verdicts(capsys):
    lines = [json.loads(line) for line in capsys.readouterr().out.splitlines()]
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
        "load_limit": 6.4,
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
