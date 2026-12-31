"""A whole timing series with scripted launches; its verdicts are really calculated."""

import pytest

from .timing_series_helpers import (
    LOAD_LIMIT,
    Benchmark,
    comparison,
    measured,
    printed,
    read,
    run_series,
    series_record,
    timing_series,
)


def printed_verdicts(capsys):
    lines = printed(capsys, "comparison")
    return {line["comparison"]: line.get("verdict") for line in lines}


def test_the_terms_are_recorded_before_the_first_launch_and_never_change(tmp_path):
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1)] * 12, cli=[measured(1)] * 12)
    seen = []

    def launch(comparison, out_path):
        seen.append(series_record(out))
        return benchmark(comparison, out_path)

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


@pytest.mark.parametrize("slower_pct", [5, 100])
def test_a_launch_that_misses_the_bound_is_kept_however_far(tmp_path, slower_pct):
    missed = measured(1 + slower_pct / 100)
    assert missed["verdict"] == "bound-not-met"
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1)] * 2 + [missed] + [measured(1)] * 9)
    run_series(out, benchmark, names=["api"])
    entries = series_record(out)["launches"]
    assert [(entry["report"], entry["kept"]) for entry in entries] == [
        (str(path), True) for path in benchmark.launched
    ]
    changes = read(out / "api-combined.json")["launch_changes_pct"]
    assert changes == pytest.approx([0] * 2 + [slower_pct] + [0] * 9)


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


@pytest.mark.parametrize(
    "report, reason",
    [
        ({"verdict": "setup-error", "error": "empty corpus"}, "empty corpus"),
        ({"verdict": "setup-error"}, "setup-error"),
        ({}, "without a usable verdict"),
    ],
)
def test_a_launch_that_measured_nothing_stops_the_series(tmp_path, report, reason):
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1), report])
    assert run_series(out, benchmark, names=["api"]) == 2
    record = series_record(out)
    assert reason in record["stopped"]
    assert record["launches"][-1]["stopped"] == record["stopped"]
    assert not (out / "api-combined.json").exists()


def test_a_failure_to_start_a_launch_reaches_the_caller(tmp_path):
    def launch(comparison, out_path):
        raise OSError("no more processes")

    with pytest.raises(OSError, match="no more processes"):
        run_series(tmp_path / "series", launch)
