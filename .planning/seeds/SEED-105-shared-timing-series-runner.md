---
id: SEED-105
status: active
scope: one story
---

# SEED-105 — Run paired timing series through one shared runner

<a id="shared-timing-series-runner"></a>

### Run paired timing series through one shared runner

**Identity:** SEED-105#shared-timing-series-runner
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/087-shared-timing-series-runner/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"fb61773db0aae733495d6bd229023df67eac7cac4b2ab7220c6e53eab3a126fa","plan":"b23ab9b1c6897a616ff84541e6b7950e5c55b9b1a89b4d94f26457d5d702563a"}}
```

**Goal:** A maintainer qualifying a change's speed starts one command and gets a
valid series, even when other sessions on the same machine want to time too.

**Beneficiary:** Maintainers who run several Lizard sessions on one machine.

**Source:** Terry's decision of 2026-12-30 on
[ODF-557](https://github.com/terryyin/open-dough/blob/main/docs/maintainer/findings/ODF-557.md).
Twelve executions between 2026-12-20 and 2026-12-25 each wrote their own series
driver, load check and rule for replacing a launch. Series overlapped, waited for
sessions that had already ended, or started on a busy machine.

**Scope:** `paired_benchmark.py` runs one launch and `combine_launches.py` judges
a finished set. This story adds the series between them as one command beside
them, and `performance.md` sends every timed qualification through it.

Required behavior:

- The command takes the comparisons, the launch count, the load limit and an
  evidence directory. It writes them, with the replacement rule, to the series
  record before the first launch. Nothing in that record changes afterwards.
- It holds one lock for the machine, across every checkout and worktree, for
  the whole series. The operating system releases the lock when the series
  process ends, however it ends. No leftover file or message holds a turn.
- Before each launch it waits until the machine is quiet. It never launches on
  a busy machine, however long it has waited. While it waits for the lock or
  for the machine it says which, and what it observed.
- Each launch is a new `paired_benchmark.py` process. With several comparisons
  the launches rotate through them.
- A launch is replaced only when its own report is invalid or the load passed
  the stated limit during it. It is never replaced for its result: a valid
  `bound-not-met` launch is kept and the series goes on. The replaced launch
  and its reason stay in the series record with its replacement.
- When every comparison has its launches, each one is judged by
  `combine_launches.py`. Every verdict is written and reported, also after one
  comparison does not pass.

Scope limits:

- The 3% limit, the minimum of 12 launches and both calculations stay as they
  are.
- One machine only. Choosing or preparing a cloud machine is not part of it.
- No order is promised among several waiting series, only that one runs at a
  time.
- The series does not stop or delay other work on the machine. It sees that
  work only as load.
- An interrupted series is not resumed. Its launches stay on disk and a new
  series starts in a new directory.

Boundary assumptions:

- A launch itself loads the machine. Planning chooses the measure of a quiet
  machine and its default limit from an observation on the shared Mac, so that
  a series does not wait for itself.
- A launch that cannot run for a reason other than load, such as a missing
  checkout or an empty corpus, stops the series with that reason. Replacing it
  would never end.

Proof condition: showing the command with real launches takes about 15 minutes
on the shared Mac, and it waits there while the machine is busy.

**Key examples:**

- Two sessions start a series: the second says it waits for the first, then
  starts when the first ends.
- The session holding the lock is killed: the waiting series starts without
  help.
- The machine stays busy: no launch starts, however long, and the command says
  what load it is waiting for.
- Load passes the stated limit during a launch: that launch is replaced and both
  are recorded.
- A launch ends `bound-not-met` on a quiet machine: it is kept and the series
  continues.
- Two comparisons finish and the first is a `confirmed-slowdown`: the second is
  still combined, and both verdicts are reported.

**Evaluation:** In the next three timed qualifications no session writes its own
driver, load check or replacement rule, and no two series overlap. Record the
result at ODF-557.
