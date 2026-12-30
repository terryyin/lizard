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
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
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
a finished set. This story adds the series between them: it holds one lock for
the machine, waits for a quiet machine, rotates through the comparisons and
replaces a launch only under a rule fixed before the first one. The lock is
released when its session ends. The 3% limit, the launch count and the
calculation stay as they are.

**Key examples:**

- Two sessions start a series: the second waits, then starts when the first ends.
- The session holding the lock is killed: the waiting series starts without help.
- The machine stays busy: no launch starts, and the command says what it is
  waiting for.
- Load passes the stated limit during a launch: that launch is replaced and both
  are recorded.

**Evaluation:** In the next three timed qualifications no session writes its own
driver, load check or replacement rule, and no two series overlap. Record the
result at ODF-557.
