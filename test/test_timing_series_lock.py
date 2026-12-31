"""One timing series at a time: real commands that share one machine lock."""

from contextlib import contextmanager
import os
import signal
import subprocess
import sys

import pytest

from .timing_series_processes import (
    EndlessLaunch,
    first_printed,
    run_command,
    started_command,
    unable_to_launch,
)


LOCK = ".lizard-timing-series.lock"
HOLD = """
import fcntl, signal, sys
lock = open(sys.argv[1], "a")
fcntl.flock(lock, fcntl.LOCK_EX)
print("held", flush=True)
signal.pause()
"""


@contextmanager
def lock_holder(home, details):
    """A process that holds the lock of the home, whose file has these bytes."""
    (home / LOCK).write_bytes(details)
    holder = subprocess.Popen(
        [sys.executable, "-c", HOLD, str(home / LOCK)], stdout=subprocess.PIPE
    )
    try:
        assert holder.stdout.readline() == b"held\n"
        yield holder
    finally:
        holder.kill()
        holder.communicate()


def assert_launched(process, out):
    """The command goes on by itself to its first launch, which cannot run."""
    process.communicate(timeout=60)
    assert process.returncode == 2
    assert (out / "api-01-1.json").exists()


def test_a_series_waits_for_the_lock_and_launches_nothing(tmp_path):
    comparisons = [unable_to_launch(tmp_path)]
    with lock_holder(tmp_path, b"process 4242, evidence in /elsewhere"):
        with started_command(tmp_path, comparisons) as process:
            line = first_printed(process)
            assert not (tmp_path / "series").exists()
    assert line["waiting_for"] == "the lock " + str(tmp_path / LOCK)
    assert "4242" in line["holder"] and "/elsewhere" in line["holder"]


@pytest.mark.parametrize("details", [b"process 4242", b"", b"\xff\x00{"])
def test_a_waiting_series_goes_on_when_the_holder_is_killed(tmp_path, details):
    comparisons = [unable_to_launch(tmp_path)]
    with lock_holder(tmp_path, details) as holder:
        with started_command(tmp_path, comparisons) as process:
            assert "the lock" in first_printed(process)["waiting_for"]
            holder.send_signal(signal.SIGKILL)
            assert_launched(process, tmp_path / "series")


def test_details_left_by_an_ended_series_hold_nothing(tmp_path):
    (tmp_path / LOCK).write_text("process 4242, evidence in /elsewhere" * 10)
    result = run_command(tmp_path, [unable_to_launch(tmp_path)])
    assert "waiting_for" not in result.stdout
    assert "4242" not in (tmp_path / LOCK).read_text()


def test_a_second_series_names_the_first_that_it_waits_for(tmp_path):
    endless = EndlessLaunch(tmp_path)
    second_out = ["--out", str(tmp_path / "second")]
    with started_command(tmp_path, [endless.comparison]) as first:
        endless.await_benchmark()
        with started_command(tmp_path, [endless.comparison], *second_out) as second:
            holder = first_printed(second)["holder"]
    assert "process %d," % first.pid in holder
    assert str(tmp_path / "series") in holder


def test_the_launch_of_a_killed_series_holds_the_lock_until_it_ends(tmp_path):
    endless = EndlessLaunch(tmp_path)
    comparisons = [unable_to_launch(tmp_path)]
    second_out = tmp_path / "second"
    with started_command(tmp_path, [endless.comparison]) as first:
        benchmark = endless.await_benchmark()
        first.kill()
        first.wait(timeout=60)
        with started_command(tmp_path, comparisons, "--out", str(second_out)) as second:
            assert "the lock" in first_printed(second)["waiting_for"]
            # The benchmark's worker runs on, and does not hold the lock.
            os.kill(benchmark, signal.SIGKILL)
            assert_launched(second, second_out)
