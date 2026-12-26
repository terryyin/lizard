---
id: SEED-101
status: active
scope: one story
---

# SEED-101 — Merge the three pull requests from first-time contributors

<a id="held-first-time-prs"></a>

### Merge the three pull requests from first-time contributors

**Identity:** SEED-101#held-first-time-prs
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"unselected"}
```

**Goal:** Merge #870, #871 and #872, which SEED-099#ad-hoc-work reviewed,
corrected, tested and timed but could not merge.

**Beneficiary:** Lizard users who analyze C, C++, Java, R and GDScript, and the
two contributors who wait for an answer.

**What holds them:** GitHub holds the test runs of first-time contributors until
a maintainer presses **Approve and run**. The agent's access token may not do
that (HTTP 403 on 2026-12-26). Only a person can clear this.

| Pull request | Head to merge | Held run |
|---|---|---|
| [#870](https://github.com/terryyin/lizard/pull/870), array, pointer and reference parameters in C, C++ and Java; fixes [#869](https://github.com/terryyin/lizard/issues/869) | `faab9c6f`, the contributor's own | [51365540111](https://github.com/terryyin/lizard/actions/runs/51365540111) |
| [#871](https://github.com/terryyin/lizard/pull/871), previous statement kept out of R function names | `a7ef9f70`, with a correction that removes a 9% slowdown | [51890982940](https://github.com/terryyin/lizard/actions/runs/51890982940) |
| [#872](https://github.com/terryyin/lizard/pull/872), one-line GDScript functions | `ec816814`, with two unused Python flags removed | [51890983992](https://github.com/terryyin/lizard/actions/runs/51890983992) |

**Scope:** merge each pull request whose run is green on the head above. If a
head or master's Python code has moved, check the affected part again first.
Commenting on the pull requests is not included.

**Key example:** given the three runs are approved and green, when each pull
request is merged with its head guarded, then master analyzes all three cases,
issue #869 is closed and master's hosted run is green.

**Proof so far:** the three merged together onto master `1491a0ab` pass the full
suite on Python 3.8 and the Nix Python (5688 passed, 6 skipped) and `make`. Up to
`6efb2411` master's Python code is the same. The timing of SEED-099 included all
three: C and C++ +0.12%, Java +1.54%, R +0.06%, Python -2.33%, limit 3%. The
details are in the SEED-099 record at commit `9898146b`,
`.planning/seeds/SEED-099-ad-hoc-work.md`.
