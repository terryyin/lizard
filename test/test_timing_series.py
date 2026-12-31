"""Observable contracts of the timing series runner; verdicts are really calculated."""

import json
import os
import signal
import subprocess
import sys

import pytest

from .test_pr_processing_skill import SCRIPTS, launch as launch_report, load_helper


if os.name == "nt":
    pytest.skip("the timing series runner is POSIX only", allow_module_level=True)

sys.path.insert(0, str(SCRIPTS))  # The runner imports its sibling scripts.
timing_series = load_helper("timing_series")
evaluate = load_helper("paired_benchmark").evaluate
UNREACHABLE_LOAD = 100000  # A real command never waits for the test machine.


def comparison(name, **changes):
    return {
        "name": name,
        "baseline": "/old",
        "candidate": "/new",
        "corpus": "/corpus",
        "workload": "api",
        **changes,
    }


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


def read(path):
    return json.loads(path.read_text())


def printed_verdicts(capsys):
    lines = [json.loads(line) for line in capsys.readouterr().out.splitlines()]
    return {line["comparison"]: line.get("verdict") for line in lines}


def run_command(directory, comparisons):
    """Run the real command; no child outlives the call."""
    source = directory / "comparisons.json"
    source.write_text(json.dumps(comparisons))
    process = subprocess.Popen(
        [
            sys.executable,
            str(SCRIPTS / "timing_series.py"),
            "--comparisons",
            str(source),
            "--out",
            str(directory / "series"),
            "--load-limit",
            str(UNREACHABLE_LOAD),
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        start_new_session=True,
    )
    try:
        process.communicate(timeout=60)
    finally:
        if process.poll() is None:
            os.killpg(process.pid, signal.SIGKILL)
        process.communicate()
    return directory / "series"


def test_the_terms_are_recorded_before_the_first_launch_and_never_change(tmp_path):
    out = tmp_path / "series"
    benchmark = Benchmark(api=[measured(1)] * 12, cli=[measured(1)] * 12)
    seen = []

    def launch(comparison, out_path):
        seen.append(read(out / "series.json"))
        benchmark(comparison, out_path)

    run_series(out, launch)
    before, after = seen[0], read(out / "series.json")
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
    entries = read(out / "series.json")["launches"]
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


def test_the_command_records_its_input_and_asks_for_12_launches(tmp_path):
    comparisons = [comparison("api", baseline=str(tmp_path / "absent"))]
    record = read(run_command(tmp_path, comparisons) / "series.json")
    assert record["comparisons"] == comparisons
    assert record["launches_per_comparison"] == 12
    assert record["load_limit"] == UNREACHABLE_LOAD


@pytest.mark.parametrize("extension", [{}, {"extension": "ns"}])
def test_each_launch_is_a_new_benchmark_process_with_its_arguments(tmp_path, extension):
    # The absent baseline ends the real benchmark before it measures anything.
    arguments = {
        "baseline": str(tmp_path / "absent"),
        "candidate": str(tmp_path / "new"),
        "corpus": str(tmp_path / "corpus"),
        "workload": "cli",
        **extension,
    }
    out = run_command(tmp_path, [{"name": "cli", **arguments}])
    report = out / "cli-01-1.json"
    script, *options = read(report)["command"]
    assert script == str(SCRIPTS / "paired_benchmark.py")
    assert dict(zip(options[::2], options[1::2])) == {
        "--out": str(report),
        **{"--" + name: value for name, value in arguments.items()},
    }
