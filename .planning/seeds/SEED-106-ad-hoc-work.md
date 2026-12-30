---
id: SEED-106
status: active
scope: one story
---

# SEED-106 — Use the process pr and process issue skills to process open Pr and issues that are new or updated in the past week that are not draft

<a id="ad-hoc-work"></a>

### Use the process pr and process issue skills to process open Pr and issues that are new or updated in the past week that are not draft

**Identity:** SEED-106#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft pull request that is new or updated in the past week.

**Beneficiary:** Lizard users who need accurate analysis, and contributors who
need a decision on their pull request.

**Scope (frozen 2026-12-30, master `2704d6e9`):** open issues and non-draft pull
requests created or updated since 2026-12-23. No open issue is in this window.

- [PR #723](https://github.com/terryyin/lizard/pull/723) at `3c9a5ad988fd` — Keep function bodies after braces in trailing return types
- [PR #760](https://github.com/terryyin/lizard/pull/760) at `a4466a7c23d9` — Count anonymous Ruby parameter slots
- [PR #832](https://github.com/terryyin/lizard/pull/832) at `daeef8638f0e` — Test Ruby heredocs in command arguments
- [PR #880](https://github.com/terryyin/lizard/pull/880) at `0dc512cdf52a` — Count C# foreach loops in cyclomatic complexity
- [PR #881](https://github.com/terryyin/lizard/pull/881) at `5354ff2d251f` — Read names with combining marks as one word
- [PR #884](https://github.com/terryyin/lizard/pull/884) at `cf630a669a68` — End Erlang functions at their own end or dot
- [PR #885](https://github.com/terryyin/lizard/pull/885) at `3a091d683826` — Keep C# statements out of the function list
- [PR #891](https://github.com/terryyin/lizard/pull/891) at `64d9f587312b` — Count no decision for a nullable generic type in Dart casts
- [PR #901](https://github.com/terryyin/lizard/pull/901) at `1a7dd395313a` — Read R pipes and user-defined operators as one token
- [PR #909](https://github.com/terryyin/lizard/pull/909) at `2398e0ec0350` — Keep the catch handlers of a C++ function-try-block in the function
- [PR #910](https://github.com/terryyin/lizard/pull/910) at `ba6612931b8f` — Read UTF-8 source files as UTF-8 on every system

**Outcome:** Each member is merged, corrected, deferred with evidence, or paused
for developer approval. Merging needs green hosted checks on the exact head, the
full suite on the merged result, and a comparison with master on public code.
Timing, declared before the first launch: all pull requests together against
master, 12 fresh launches of 20 pairs each, limit 3% on the upper bound. API on
C#, Erlang, R, R with `-Ecognitive`, and C and C++; CLI on Python, Java,
JavaScript, Go, Ruby and Dart together. The contributors' own 12-launch bounds
stand for #723, #760, #880, #881 and #891.

**Result (2026-12-30):** 10 of the 11 pull requests are merged. #910 waits for the
developer, so the story stays open.

- **Merged unchanged at the heads above:** #723, #760, #832, #880, #884, #885,
  #891, #901, #909.
- **Merged after a correction on the contributor's branch:** #881 at `d930b012`.
  A pattern gets only the ranges of marks that its source holds. With every mark
  of Unicode, each pattern took 0.18 seconds to compile instead of 0.01, and the
  CLI was 24% slower on 240 files of which one held a mark.
- **#910, UTF-8 on every system: ready, but its hosted run is held.** GitHub waits
  for a maintainer to press **Approve and run** on
  [run 52667924348](https://github.com/terryyin/lizard/actions/runs/52667924348).
  The head to merge is `de30233c`. Two corrections are on the contributor's
  branch: a merge of master, whose `auto_read` passes keyword arguments on, and
  the patch target of the two new tests, which did not resolve before Python 3.12.
- No comment was posted, and no pull request was closed by hand.

**Direction check:** all 11 fix existing results or reading, and change no
option, output format or public API.

**Proof:** master at `a1b607ad` has the product code and tests of the tested
candidate without the two files of #910. Full suite on the Nix Python: 6103
passed and 6 skipped (5977 before), 6105 with #910, and `make` is clean. Master
and the candidate were compared on 3,380 files of 16 public projects. Users will
see these changes:

- C++: a function with a braced trailing return type, such as
  `-> decltype(Box{})`, keeps its body. A function-try-block keeps its handlers,
  and each `catch` adds one to the CCN.
- C#: `foreach` adds one to the CCN, in 110 of 698 functions here. Statements in
  accessors and at the top level are no longer functions named `if` or `lock`.
- Erlang: a function ends at its own dot. 1,563 of 9,344 functions end later, and
  92 earlier, where a fun was the last expression.
- Dart: the `?` of `as List<int>?` is no decision. The CCN goes down in 156 of 725
  functions, mostly in generated files.
- R: `|>` and `%text%` are one token. The CCN goes down in 33 of 739 functions,
  and the cognitive complexity in 146 and up in 4.
- Ruby: `*`, `**`, `&` and `...` count as parameters, in 98 of 986 functions.
- A name with a combining mark, such as `β̂` or `नमस्ते`, is one word.

**Performance:** all pull requests together, 12 fresh launches of 20 pairs,
limit 3%. All pass.

| Workload | Change | 95% interval |
|---|---|---|
| CLI, 240 files in six languages | +2.26% | +1.86% to +2.66% |
| API, C# | -0.16% | -1.01% to +0.70% |
| API, C and C++ | +0.37% | -0.44% to +1.19% |
| API, Erlang | -4.85% | -6.18% to -3.50% |
| API, R | -1.33% | -2.25% to -0.41% |
| API, R with `-Ecognitive` | -1.24% | -2.81% to +0.36% |

One of the 240 CLI files holds a combining mark. Each pattern that such a file
uses is compiled once more in a process, which is about 0.03 seconds here.

**Found on the way, not in this set:** `auto f() -> int try { } catch (...) { }`
still reports its handler as a function named `catch`, as before.
