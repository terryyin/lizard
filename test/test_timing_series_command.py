"""The timing series command as a real process, up to its first launch."""

from contextlib import contextmanager, suppress
import json
import os
import select
import signal
import subprocess
import sys

import pytest

from .test_pr_processing_skill import SCRIPTS
from .timing_series_helpers import comparison, read, series_record


UNREACHABLE_LOAD = 100000  # A real command never waits for the test machine.


@contextmanager
def started_command(directory, comparisons, *options):
    """Start the real command into directory/series; no child outlives the block."""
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
            *options,
        ],
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    try:
        yield process
    finally:
        # Its launch can still run when the command itself has ended. macOS answers
        # PermissionError for a group in which every process has ended.
        with suppress(ProcessLookupError, PermissionError):
            os.killpg(process.pid, signal.SIGKILL)
        process.communicate()


def run_command(directory, comparisons, *options):
    with started_command(directory, comparisons, *options) as process:
        output, errors = process.communicate(timeout=60)
    return subprocess.CompletedProcess(process.args, process.returncode, output, errors)


def test_the_command_records_its_input_and_asks_for_12_launches(tmp_path):
    comparisons = [comparison("api", baseline=str(tmp_path / "absent"))]
    run_command(tmp_path, comparisons)
    record = series_record(tmp_path / "series")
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
    run_command(tmp_path, [{"name": "cli", **arguments}])
    report = tmp_path / "series" / "cli-01-1.json"
    script, *options = read(report)["command"]
    assert script == str(SCRIPTS / "paired_benchmark.py")
    assert dict(zip(options[::2], options[1::2])) == {
        "--out": str(report),
        **{"--" + name: value for name, value in arguments.items()},
    }


def test_a_launch_that_cannot_run_stops_the_series_with_its_error(tmp_path):
    absent = str(tmp_path / "absent")
    result = run_command(tmp_path, [comparison("api", baseline=absent)])
    assert result.returncode == 2
    printed = [json.loads(line) for line in result.stdout.splitlines()]
    error = next(line["error"] for line in printed if "error" in line)
    assert absent in error
    record = series_record(tmp_path / "series")
    assert record["stopped"] == error
    assert not record["launches"][0].get("kept")


def test_a_stopped_series_launches_and_judges_nothing_more(tmp_path):
    absent = str(tmp_path / "absent")
    comparisons = [comparison(name, baseline=absent) for name in ("api", "cli")]
    result = run_command(tmp_path, comparisons)
    written = {path.name for path in (tmp_path / "series").iterdir()}
    assert written == {"series.json", "api-01-1.json"}
    assert '"comparison"' not in result.stdout


def test_a_launch_that_ends_without_a_report_stops_the_series(tmp_path):
    result = run_command(tmp_path, [comparison("api", workload="unknown")])
    assert result.returncode == 2
    assert "invalid choice: 'unknown'" in result.stderr
    reason = series_record(tmp_path / "series")["stopped"]
    assert "without a report" in reason
    assert reason in result.stdout


@pytest.mark.parametrize(
    "names, options, message",
    [
        ([], [], "--comparisons must list at least one comparison"),
        (["api"], ["--launches", "11"], "--launches must be at least 12"),
        (["api", "api"], [], "each comparison needs its own name"),
        (["api", "API"], [], "each comparison needs its own name"),
    ],
)
def test_unusable_terms_are_refused_before_a_launch(tmp_path, names, options, message):
    result = run_command(tmp_path, [comparison(name) for name in names], *options)
    assert result.returncode == 2
    assert message in result.stderr
    assert not (tmp_path / "series").exists()


def test_an_existing_evidence_directory_is_refused_and_left_alone(tmp_path):
    earlier = tmp_path / "series" / "series.json"
    earlier.parent.mkdir()
    earlier.write_text("earlier evidence")
    result = run_command(tmp_path, [comparison("api")])
    assert result.returncode == 2
    assert "--out exists" in result.stderr
    assert list(earlier.parent.iterdir()) == [earlier]
    assert earlier.read_text() == "earlier evidence"


def test_a_waiting_command_shows_the_machine_load_through_a_pipe_at_once(tmp_path):
    below_any_load = ["--load-limit", "-1"]
    with started_command(tmp_path, [comparison("api")], *below_any_load) as process:
        readable, _, _ = select.select([process.stdout], [], [], 60)
        assert readable, "nothing was printed while the command waits"
        line = json.loads(process.stdout.readline())
        assert process.poll() is None
    assert line["waiting_for"] == "the machine"
    assert line["load"] >= 0
    assert [path.name for path in (tmp_path / "series").iterdir()] == ["series.json"]


def test_the_default_load_limit_is_four_tenths_of_the_cpus():
    result = subprocess.run(
        [sys.executable, str(SCRIPTS / "timing_series.py"), "--help"],
        stdout=subprocess.PIPE,
        text=True,
        timeout=60,
    )
    described = " ".join(result.stdout.split())
    assert "(default: %s)" % (0.4 * os.cpu_count()) in described


def test_an_interrupted_command_ends_with_its_running_launch(tmp_path):
    started = tmp_path / "started"
    os.mkfifo(str(started))
    # A checkout that reports its import, then measures until its benchmark ends.
    checkout = tmp_path / "checkout"
    checkout.mkdir()
    (checkout / "lizard.py").write_text(
        "import sys\nopen(%r, 'w').write('started')\nsys.stdin.read()\n" % str(started)
    )
    corpus = tmp_path / "corpus"
    corpus.mkdir()
    (corpus / "a.py").write_text("")
    entry = comparison(
        "api", baseline=str(checkout), candidate=str(checkout), corpus=str(corpus)
    )
    # Children of a shell's background job ignore SIGINT unless it is set here.
    signal.signal(signal.SIGINT, signal.default_int_handler)
    with started_command(tmp_path, [entry]) as process:
        # Opened for writing too, so that opening does not wait for the launch.
        with open(os.open(str(started), os.O_RDWR), "rb", buffering=0) as events:
            assert select.select([events], [], [], 60)[0], "no launch started"
        process.send_signal(signal.SIGINT)
        # The launch holds the same pipes, so they close only when it has ended too.
        process.communicate(timeout=60)
    assert process.returncode == -signal.SIGINT
