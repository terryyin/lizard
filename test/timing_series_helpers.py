"""Shared input and evidence readers of the timing series tests."""

import json
import os

import pytest


if os.name == "nt":  # Importing this module skips the importing test file.
    pytest.skip("the timing series runner is POSIX only", allow_module_level=True)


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
