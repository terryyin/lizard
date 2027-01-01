"""The timing series command as a real process, with its own machine lock."""

from contextlib import contextmanager, suppress
import json
import os
import select
import signal
import subprocess
import sys

from .test_pr_processing_skill import SCRIPTS
from .timing_series_helpers import comparison


UNREACHABLE_LOAD = 100000  # A real command never waits for the test machine.


@contextmanager
def started_command(directory, comparisons, *options):
    """Start the real command into directory/series; no child outlives the block.

    Its home is the directory, so it shares a lock only with commands started there.
    """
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
        env={**os.environ, "HOME": str(directory)},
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


def first_printed(process):
    """The first line of a command that is still running."""
    readable, _, _ = select.select([process.stdout], [], [], 60)
    assert readable, "the command printed nothing"
    line = json.loads(process.stdout.readline())
    assert process.poll() is None
    return line


def unable_to_launch(directory, name="api"):
    """A comparison whose launch ends at once, as its baseline checkout is absent."""
    return comparison(name, baseline=str(directory / "absent"))


class EndlessLaunch:
    """A comparison whose benchmark and worker run until they are killed."""

    def __init__(self, directory):
        self.started = directory / "started"
        os.mkfifo(str(self.started))
        checkout = directory / "checkout"
        checkout.mkdir()
        (checkout / "lizard.py").write_text(
            "import os, signal\n"
            "open(%r, 'w').write(str(os.getppid()))\n"
            "signal.pause()\n" % str(self.started)
        )
        corpus = directory / "corpus"
        corpus.mkdir()
        (corpus / "a.py").write_text("")
        self.comparison = comparison(
            "api", baseline=str(checkout), candidate=str(checkout), corpus=str(corpus)
        )

    def await_benchmark(self):
        """Return the benchmark's process ID once its worker runs."""
        # Opened for writing too, so that opening does not wait for the launch.
        with open(os.open(str(self.started), os.O_RDWR), "rb", buffering=0) as events:
            assert select.select([events], [], [], 60)[0], "no launch started"
            return int(events.read(100))
