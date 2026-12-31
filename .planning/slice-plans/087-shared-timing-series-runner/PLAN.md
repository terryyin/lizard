# 087 — Run paired timing series through one shared runner

**Source:** [Run paired timing series through one shared runner](../../seeds/SEED-105-shared-timing-series-runner.md#shared-timing-series-runner)

**Identity:** SEED-105#shared-timing-series-runner

## Goal and scope

A maintainer starts one command, `timing_series.py`, beside `paired_benchmark.py`
and `combine_launches.py` in `.agents/skills/lizard-process-pr/scripts/`. It holds
the machine's lock, waits for a quiet machine, runs the launches in rotation,
replaces a launch only under the rule it wrote down first, and judges every
comparison. `performance.md` sends timed qualifications through it.

Excluded, as in the seed: any change to the 3% limit, the minimum of 12 launches
or either calculation; a cloud machine; an order among waiting series; stopping
other work; resuming an interrupted series. Also excluded: a cap on replacements.
Each replacement is reported as it happens, and a person can stop the series.

Assumption: every session on the machine runs under the same user account, so one
file in that user's home directory is one lock for the machine.

## Outside-in proof

New tests go in a new file, `test/test_timing_series.py`. The existing
`test/test_pr_processing_skill.py` has 265 lines, over the 250-line check, and
this plan does not edit it.

Two entry points carry the proof:

- **The command**, run as a real process, for the lock and for a launch that
  cannot run. A launch whose baseline checkout is missing ends in under a second,
  so these tests need no substitute.
- **`run_series`**, the function the command calls, for a whole series. A real
  series takes at least ten minutes and needs a machine the test cannot make busy,
  so `run_series` takes three collaborators that the command supplies for real:
  `launch(comparison, out_path)`, which starts one `paired_benchmark.py` process
  and returns it, for `run_series` to await while it reads the load; `load()`, which returns the 1-minute
  load average; and `pause(seconds)`. Tests pass a `launch` that writes a report
  in `paired_benchmark.py`'s own shape, and a scripted `load`. Judging is not
  substituted: the tests read the verdicts that the real `combine_launches.py`
  calculation gives.

| Promise | Slice | Proof |
|---|---|---|
| The comparisons, launch count, load limit and rule are on disk before the first launch and do not change | 1 | `series.json` read inside the first `launch` call, and again at the end |
| Launches rotate through the comparisons, each a new process with its own report | 1 | The order of `launch` calls and their paths; the command line that the real `launch` builds |
| A valid `bound-not-met` launch is kept and the series goes on | 1 | A series with one such launch ends with 12 launches for that comparison and none replaced |
| Every comparison is judged and reported, also after one does not pass | 1 | Two comparisons, the first a `confirmed-slowdown`: both combined files exist, both verdicts are printed, exit code 1 |
| A launch that cannot run for a reason other than load stops the series with that reason | 2 | The command with a missing baseline: exit code 2, the launch's error printed, no second launch |
| No launch starts on a busy machine, however long, and the command says what it waits for | 3 | A `load` above the limit for many readings, then below: no `launch` call before the drop; the waiting line names the load and the limit |
| A launch that load reached is replaced, and both are recorded | 4 | A `load` that passes the limit during one launch: `series.json` lists that launch with its reason and its replacement; the comparison still has 12 kept launches |
| A launch is never replaced for its result | 4 | A launch far over the 3% limit on a quiet machine stays among the 12 |
| The second series waits for the first and says so | 5 | A process holds the lock; the command prints that it waits for the lock and starts no launch |
| A killed holder frees the lock without help | 5 | The holder gets `SIGKILL`; the waiting command goes on to its first launch |
| Qualifications go through the command, and it works with the real scripts | 6 | A real series, started by the command line `performance.md` gives |

Local gates: `AGENTS.md` requires `nix develop -c python -m pytest` before a
change is complete, and `nix develop -c make` for format checking. Each slice's
focused check is `nix develop -c python -m pytest test/test_timing_series*.py
test/test_pr_processing_skill.py`.

Layout: `run_series` tests are in `test/test_timing_series.py` and, for load and
replacement, `test/test_timing_series_load.py`. Tests of the real command are in
`test/test_timing_series_command.py` and, for the lock,
`test/test_timing_series_lock.py`. All take their Windows skip from
`test/timing_series_helpers.py`.

## Architecture

Existing solutions were searched for in `.agents/skills/lizard-process-pr/` and in
the retained drivers under `.planning/evidence/` of the main checkout.
`paired_benchmark.py` owns one launch and `combine_launches.py` owns the verdict;
both are reused unchanged and neither is copied. No series runner exists in the
repository. The twelve drivers ODF-557 describes lived in evidence directories,
and `pr-743/f74ce68a/run.py` is the one still on disk. It is the gap this plan
fills, not a module to extend.

`timing_series.py` owns the series: the lock, the wait, the rotation, the
replacement rule and the series record. It calls `combine_launches.combine` for
the verdict rather than calculating one. The scripts stay outside `lizard_core`
and outside the published package. No Accepted ADR bears on a maintainer script,
and the project has no North Star.

## Decisive premises

Observed on 2026-12-31 in this workspace at `8a808dc4`, on the shared Mac
(macOS 26.6.2, 16 CPUs), with Python 3.9.11 from `nix develop`.

| Premise | Consumer | Observation | Result |
|---|---|---|---|
| A killed process releases its file lock at once | 5 | `nix develop -c python`: a child takes `fcntl.flock(LOCK_EX)`; the parent is refused with `LOCK_NB`, sends `SIGKILL`, then takes the lock | Refused while the child lived; taken 0.000 s after the kill |
| The temporary directory is not one place for every session | 5 | `tempfile.gettempdir()` outside and inside `nix develop` | `/var/folders/…/T` outside, `/tmp/nix-shell.ympNyB` inside. `~` is `/Users/terryyin` in both, so the lock file goes in the home directory |
| A series does not wait for itself under a limit of 0.4 per CPU | 3, 4 | `load_before` and `load_after` of the 105 launches in the main checkout's `.planning/evidence/seed-106/` and `pr-743/` | The quiet series of 2026-12 ran at a 1-minute load of 2.4 to 4.4 including its own launch. Launches with recorded competing work show 5.5 to 23.6. On 16 CPUs the limit is 6.4 |
| A launch that cannot run ends quickly with an error in its report | 2, 5 | `nix develop -c python -m pytest test/test_pr_processing_skill.py` | 16 passed in 0.97 s; `test_failed_setup_cannot_pass_or_overwrite_previous_result` reads `missing lizard.py` from the report and exit code 1 |
| pytest collects a new `test/test_timing_series.py` | 1–5 | `setup.cfg` `python_files = test*`, and the run above collecting its sibling | Collected |
| Nothing enumerates the scripts directory | 1 | Search for `lizard-process-pr` in Python, YAML, TOML, Nix, cfg files and the `Makefile` | One match: `SCRIPTS` in `test/test_pr_processing_skill.py`, which loads helpers by name. `make pep8` and `pylint` do not cover `.agents/` |

Unverified: that 0.4 per CPU separates launches that competing work spoils from
those it does not. The retained reports show launches at loads of 6 to 12 that
still agree with their neighbours. The story fixes the procedure, and the limit is
a stated input that a qualification can lower. This blocks no slice.

## Current decisions

- **Input.** `--comparisons FILE --out DIR [--launches N] [--load-limit L]`.
  The file is a JSON list; each entry has `name`, `baseline`, `candidate`,
  `corpus`, `workload` and an optional `extension`, the arguments of
  `paired_benchmark.py`. `--launches` defaults to 12 and refuses fewer. `--out`
  must not exist yet, as launch reports are never overwritten.
- **Series record.** `DIR/series.json` holds the comparisons, launch count, load
  limit and the rule's text before the first launch, and gains one entry per
  launch: its report path, the loads read, and `kept` or `replaced` with the
  reason. Launch reports are `DIR/<name>-<NN>-<attempt>.json`; combined verdicts
  are `DIR/<name>-combined.json`.
- **Quiet.** The measure is the 1-minute load average, `os.getloadavg()[0]`. The
  default limit is 0.4 × `os.cpu_count()`. The command reads the load before each
  launch and every 5 seconds during it, and waits without a time limit.
- **The rule**, in this order for a finished launch: a load reading above the
  limit during it replaces it; otherwise an error in its report stops the series;
  otherwise `inconclusive-short-batches` replaces it; otherwise `passes` or
  `bound-not-met` keeps it, whatever its result; otherwise it stops the series.
- **Lock.** `fcntl.flock` on `~/.lizard-timing-series.lock`, taken before the
  series record is written and never released by the code. The file holds the
  holder's process ID and `--out`, so that a waiting series can name what it
  waits for. A running launch inherits the open lock file, because it outlives a
  killed series by up to a minute at a load below the limit: the lock is free
  once the series and its launch have both ended. Tests point `HOME` at a temporary directory.
- **Exit codes.** 0 when every comparison passes, 1 when the series is complete
  and one does not, 2 when the series stops.

## Slices

### 1. A series runs its launches in rotation and judges every comparison
Type: Behavior
Status: done
Proof: `test/test_timing_series.py` through `run_series` with a scripted `launch` and a quiet `load`; the series record, the call order and the printed verdicts as mapped above.

Behavior: given two comparisons and a launch count of 12 → when the series runs on
a quiet machine → then `series.json` holds the comparisons, count, limit and rule
before the first launch; the 24 launches alternate between the comparisons, each
with its own report path; a valid `bound-not-met` launch is kept; each comparison
gets a combined file from `combine_launches.combine`; and both verdicts are
printed, with exit code 1 when the first is a `confirmed-slowdown`.

### 2. A launch that cannot run stops the series
Type: Behavior
Status: done
Proof: the command as a real process with a missing baseline checkout; exit code 2, the report's error on standard output, one launch report on disk.

Behavior: given a comparison whose baseline checkout does not exist → when the
command runs → then the first launch's own error is printed, the series record
marks the series stopped with that reason, no further launch starts and no
verdict is claimed. An existing `--out` and fewer than 12 launches are refused
before any launch.

### 3. No launch starts on a busy machine
Type: Behavior
Status: done
Proof: `run_series` with a `load` above the limit for more readings than any time limit would allow, then below; no `launch` call before the drop, and the waiting line.

Behavior: given a load above the stated limit → when a launch is due → then no
launch starts, however many readings pass, and the command prints that it waits
for the machine with the load it read and the limit; once a reading is at or
below the limit, the launch starts. The same wait applies before every launch,
replacements included.

### 4. A launch that load reached is replaced, and both are recorded
Type: Behavior
Status: done
Proof: `run_series` with a `load` that passes the limit during the third launch, and a far-over-limit result on a quiet launch; the entries of `series.json` and the 12 kept reports given to `combine`.

Behavior: given a load reading above the limit while a launch runs → when that
launch ends → then it is recorded as replaced with the reading and the limit, a
replacement runs in its place after the machine is quiet, and the replacement is
among the 12 that are judged while the replaced one is not. A launch whose report
is `inconclusive-short-batches` is replaced the same way. A launch that ends
`bound-not-met`, however far over, on a quiet machine is kept.

### 5. One series at a time on the machine
Type: Behavior
Status: done
Proof: the command as a real process while a helper process holds the lock under a temporary `HOME`; its waiting line, no launch report while the holder lives, and its first launch after the holder gets `SIGKILL`.

Behavior: given a series that holds the machine's lock → when a second series
starts from any checkout → then the second prints that it waits for the lock,
with the holder's process ID and evidence directory, and starts no launch; when
the holder ends, also by `SIGKILL`, the second goes on without help.

### 6. Timed qualifications go through the command
Type: Behavior
Status: done
Proof: one real series on the shared Mac, started with the command line from `performance.md`: one `api` comparison of this checkout against itself on a small corpus, 12 launches. Retain `series.json`, the combined file and the terminal output under `.planning/evidence/seed-105/`, uncommitted.

Behavior: given `performance.md` and the `lizard-process-pr` skill → when a
maintainer follows "Judge a bound from fresh launches" → then the steps name
`timing_series.py` with its comparisons file as the way to run the launches, the
hand-written rotation, load inspection and replacement steps are gone, and
`combine_launches.py` stays documented for judging a set that already exists. The
real series started that way ends with 12 kept launches and a verdict.

Proof condition: the real series needs about 15 minutes of launches on the shared
Mac and waits by itself while the 1-minute load is above 6.4. Check with
`python3 -c "import os; print(os.getloadavg())"`. If the machine stays busy, the
waiting output is itself the observation for slice 3's promise on the real host,
and the verdict waits for a quieter hour.

Proof on 2026-12-31: the real series ran by itself from 10:51 to 12:11 with the
command line from `performance.md` and exit code 0. Of 25 launches, 12 were kept
and 13 replaced, all for load, with peaks of 6.49 to 17.29 against 6.4. Two kept
launches were `bound-not-met` and six replaced ones had the verdict `passes`, so
the result decided nothing. Verdict `passes`: change +0.14%, 95% interval
[-0.88%, 1.17%]. Kept launches ran at loads of 3.43 to 6.29, so a quiet series
does not wait for itself, and a launch took 52 to 64 seconds. Then
`nix develop -c make`: 6152 passed, 6 skipped, style clean.

## Refinement and concerns

Slice-plan refinement was not needed: six slices, each with one outcome and one
proof loop, and all on one model, the series with its record and its rule.

This review found no remaining slice-specific concern. Slices 3 and 4 share the
load reading; slice 3 introduces it and slice 4 adds readings during a launch.

## Execution complete

Product advice: no change to the queue or to the direction. The default load limit
of 0.4 per CPU held for its first series. In a busy hour it replaced 8 of 10
launches, so consider a different limit only if the next timed qualifications
often fail to finish.

## Story obligations

### G1. Two comparisons with one name share their report paths
Reported: slice 1 — "two comparisons with the same name would share report paths"
Story clause: "When every comparison has its launches, each one is judged by `combine_launches.py`."
Disposition: proved by slice 2: `test/test_timing_series_command.py` `test_unusable_terms_are_refused_before_a_launch`

### G2. The default load limit has no test
Reported: slice 1 — "The `--load-limit` default has no test."
Story clause: "Planning chooses the measure of a quiet machine and its default limit from an observation on the shared Mac"
Disposition: proved by slice 3: `test/test_timing_series_command.py` `test_the_default_load_limit_is_four_tenths_of_the_cpus`

### G3. A launch with an error report is kept until the rule's stop exists
Reported: slice 1 — "Launch with an error report: it is recorded as `kept` for now and the series runs on."
Story clause: "stops the series with that reason"
Disposition: proved by slice 2: `test/test_timing_series_command.py` `test_a_launch_that_cannot_run_stops_the_series_with_its_error`

### G4. A report with neither a valid verdict nor an error is kept
Reported: slice 2 — "a report with verdict `setup-error` but no `error` is still recorded as kept"
Story clause: "A launch that cannot run for a reason other than load, such as a missing checkout or an empty corpus, stops the series with that reason."
Disposition: proved by slice 4: `test/test_timing_series.py` `test_a_launch_that_measured_nothing_stops_the_series`

### G5. An empty comparisons list succeeds
Reported: slice 2 — "An empty list exits 0."
Story clause: "When every comparison has its launches, each one is judged by `combine_launches.py`."
Disposition: proved by slice 3: `test/test_timing_series_command.py` `test_unusable_terms_are_refused_before_a_launch`

### G6. The real command is not seen to wait and then launch
Reported: slice 3 — "No test shows the real command waiting and then launching; that sequence is proved only through `run_series`."
Story clause: "Before each launch it waits until the machine is quiet."
Disposition: proved by slice 6: the real series of 2026-12-31 on the shared Mac, `.planning/evidence/seed-105/`: 12 of its 25 launches followed a wait of 30 to 1116 seconds at loads of 6.47 to 24.19, and each started at or below the limit of 6.4

### G7. A killed series leaves its launch running
Reported: slice 4 — "If the command is ended by SIGTERM or SIGKILL, its running benchmark is not stopped."
Story clause: "No order is promised among several waiting series, only that one runs at a time."
Disposition: proved by slice 5: `test/test_timing_series_lock.py` `test_the_launch_of_a_killed_series_holds_the_lock_until_it_ends`

### G8. An evidence directory created during the lock wait ends in a traceback
Reported: slice 5 — "`--out` created during the wait: from reading the code, this ends in a `FileExistsError` traceback with exit code 1, and nothing is overwritten."
Story clause: "a new series starts in a new directory"
Disposition: no user cost "A maintainer qualifying a change's speed starts one command and gets a valid series": it needs two sessions to name one evidence directory, no evidence is overwritten or judged, and the error names the directory

### G9. An unusable comparisons file ends in a traceback
Reported: slice 6 — "a missing or malformed comparisons file, or an entry without `name`, ends in a Python traceback with exit code 1"
Story clause: "The command takes the comparisons, the launch count, the load limit and an evidence directory."
Disposition: no user cost "A maintainer qualifying a change's speed starts one command and gets a valid series": it ends at once, before the lock and any launch, writes no evidence or verdict, and the traceback names the file or field
