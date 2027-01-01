"""How the machine's load delays a launch of a timing series or has it replaced."""

from pathlib import Path

import pytest

from .timing_series_helpers import (
    LOAD_LIMIT,
    Machine,
    measured,
    printed,
    read,
    run_on,
    series_record,
)


SECONDS = 12  # A launch this long has its load read four times:
QUIET = [1, 1, 1, 1]  # before it, after 5 and 10 seconds, and when it has ended.
SHORT = measured(1, batch_seconds=0.5)


def outcomes(out):
    """Each launch's report name and whether it was kept or replaced, in order."""
    return [
        (Path(entry["report"]).name, "kept" if "kept" in entry else "replaced")
        for entry in series_record(out)["launches"]
    ]


def kept_first_attempts(numbers):
    return [("api-%02d-1.json" % number, "kept") for number in numbers]


def test_no_launch_starts_on_a_busy_machine_however_long_it_waits(tmp_path):
    a_week_of_half_minutes = 7 * 24 * 60 * 2
    machine = Machine(*[6.5] * a_week_of_half_minutes, 6.3)
    run_on(machine, tmp_path / "series")
    assert machine.loads_at_launch == [6.3] * 12


def test_every_later_launch_waits_for_the_machine_too(tmp_path):
    before_and_at_the_end = [1, 1]
    machine = Machine(*before_and_at_the_end, 9, 8, 2)
    run_on(machine, tmp_path / "series")
    assert machine.loads_at_launch == [1] + [2] * 11


def test_a_load_at_the_limit_is_quiet_before_and_during_a_launch(tmp_path):
    machine = Machine(*[LOAD_LIMIT] * len(QUIET), 1)
    run_on(machine, tmp_path / "series", seconds=SECONDS)
    assert machine.loads_at_launch == [LOAD_LIMIT] + [1] * 11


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
    waited, before_and_at_the_end = [9], [1, 1]
    run_on(Machine(*waited, *before_and_at_the_end, 8, 2), out)
    entries = series_record(out)["launches"]
    assert [entry["loads"][0] for entry in entries] == [1] + [2] * 11


@pytest.mark.parametrize(
    "third_launch", [[1, 9.5, 2, 1], [1, 2, 9.5, 1], [1, 2, 3, 9.5]]
)
def test_a_launch_that_load_reached_is_replaced_and_both_are_recorded(
    tmp_path, third_launch
):
    out = tmp_path / "series"
    run_on(Machine(*QUIET * 2, *third_launch, 1), out, seconds=SECONDS)
    assert outcomes(out) == [
        *kept_first_attempts([1, 2]),
        ("api-03-1.json", "replaced"),
        ("api-03-2.json", "kept"),
        *kept_first_attempts(range(4, 13)),
    ]
    reason = series_record(out)["launches"][2]["replaced"]
    assert "9.5" in reason and str(LOAD_LIMIT) in reason


def test_the_replacement_is_judged_and_the_replaced_launch_is_not(tmp_path):
    out = tmp_path / "series"
    reports = [measured(1), measured(1), measured(1.5), measured(1.01)]
    machine = Machine(*QUIET * 2, 1, 9.5, 1)
    assert run_on(machine, out, *reports, seconds=SECONDS) == 0
    changes = read(out / "api-combined.json")["launch_changes_pct"]
    assert changes == pytest.approx([0, 0, 1] + [0] * 9)


def test_a_replacement_waits_for_a_quiet_machine(tmp_path):
    machine = Machine(1, 2, 3, 9.5, 8, 7, 4)
    run_on(machine, tmp_path / "series", seconds=SECONDS)
    assert machine.loads_at_launch == [1] + [4] * 12


def test_the_load_is_read_every_5_seconds_and_when_the_launch_ends(tmp_path):
    out = tmp_path / "series"
    before, during, at_the_end = [1], list(range(20, 31)), [40]
    run_on(Machine(*before, *during, *at_the_end, 1), out, seconds=60)
    first = series_record(out)["launches"][0]
    assert first["loads"] == before + during + at_the_end


def test_short_batches_are_replaced_as_often_as_they_occur(tmp_path):
    out = tmp_path / "series"
    assert run_on(Machine(1), out, *[SHORT] * 20) == 0
    assert outcomes(out) == [
        *[("api-01-%d.json" % attempt, "replaced") for attempt in range(1, 21)],
        ("api-01-21.json", "kept"),
        *kept_first_attempts(range(2, 13)),
    ]
    reasons = {entry["replaced"] for entry in series_record(out)["launches"][:20]}
    assert all("inconclusive-short-batches" in reason for reason in reasons)


def test_an_error_does_not_stop_the_series_when_load_reached_the_launch(tmp_path):
    out = tmp_path / "series"
    failed = {"verdict": "setup-or-measurement-error", "error": "worker timeout"}
    assert run_on(Machine(1, 9.5, 1), out, failed) == 0
    assert outcomes(out)[:2] == [
        ("api-01-1.json", "replaced"),
        ("api-01-2.json", "kept"),
    ]


def test_each_replacement_is_printed_with_its_reason_before_the_next_launch(
    tmp_path, capsys
):
    out = tmp_path / "series"
    printed_by_then = []

    class WatchedMachine(Machine):
        def load(self):
            printed_by_then.append(printed(capsys, "replaced"))
            return super().load()

    run_on(WatchedMachine(1, 9.5, 1), out, measured(1), SHORT)
    over_the_limit, short = series_record(out)["launches"][:2]
    before_and_at_the_end = [[], []]
    assert printed_by_then[:6] == [
        *before_and_at_the_end,
        [over_the_limit],
        [],
        [short],
        [],
    ]
