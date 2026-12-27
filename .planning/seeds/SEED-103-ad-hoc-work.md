---
id: SEED-103
status: active
scope: one story
---

# SEED-103 — Use the process PR and process issue skills to process the open issues and PR that are new or updated in the last week and is not draft.

<a id="ad-hoc-work"></a>

### Use the process PR and process issue skills to process the open issues and PR that are new or updated in the last week and is not draft.

**Identity:** SEED-103#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft pull request that is new or updated in the past week.

**Beneficiary:** Lizard users who need accurate analysis, and contributors who
need a decision on their pull request.

**Scope (frozen 2026-12-27 00:10 UTC, master `8c255b10`):** open issues and
non-draft pull requests created or updated since 2026-12-20. No open issue is in
this window; the latest, #856, was last updated on 2026-12-15.

- [PR #661](https://github.com/terryyin/lizard/pull/661) at `30c3060a16c7` — Test Kotlin metrics after nested block comments
- [PR #698](https://github.com/terryyin/lizard/pull/698) at `4a8419e397bc` — Skip script text in Svelte markup expressions
- [PR #701](https://github.com/terryyin/lizard/pull/701) at `1cb7049a62d5` — Count Go callback parameters once
- [PR #704](https://github.com/terryyin/lizard/pull/704) at `e121cc0cf9f4` — Keep general fan-out stable across files
- [PR #708](https://github.com/terryyin/lizard/pull/708) at `cbc8f148c048` — Keep function ranges when C and Objective-C use template as a name
- [PR #709](https://github.com/terryyin/lizard/pull/709) at `0bc9097d9f3b` — Preserve division after TypeScript non-null assertions and comments
- [PR #714](https://github.com/terryyin/lizard/pull/714) at `c878ae6bae22` — Read functions in JavaScript destructuring default arrays
- [PR #722](https://github.com/terryyin/lizard/pull/722) at `9e9c5cf5bf6e` — Keep names and parameters for Lua colon methods
- [PR #726](https://github.com/terryyin/lizard/pull/726) at `2b92a41cf158` — Fix JavaScript nesting after returning a parameter named let
- [PR #736](https://github.com/terryyin/lizard/pull/736) at `60c2033cae32` — Skip method signatures in ambient TypeScript classes
- [PR #747](https://github.com/terryyin/lizard/pull/747) at `c478ec20311f` — Keep JavaScript return regexes after a trailing decimal point
- [PR #748](https://github.com/terryyin/lizard/pull/748) at `a6e24d1f4b65` — Treat elseif as an identifier in JavaScript and TypeScript
- [PR #749](https://github.com/terryyin/lizard/pull/749) at `7e571d6006e4` — Read JavaScript and TypeScript members named interface
- [PR #767](https://github.com/terryyin/lizard/pull/767) at `1c7ddf9771d7` — Recognize spaced conditional directives in CPre
- [PR #773](https://github.com/terryyin/lizard/pull/773) at `70e6172058f8` — Count Ruby nesting within each structure
- [PR #786](https://github.com/terryyin/lizard/pull/786) at `daf2be7e73b0` — Keep Kotlin forgiveness with the declaration after an expression body
- [PR #805](https://github.com/terryyin/lizard/pull/805) at `dbbbbc69c6c7` — Fix JavaScript nesting after a semicolon ends an expression arrow
- [PR #812](https://github.com/terryyin/lizard/pull/812) at `56c4a099af35` — Fix nesting depth in Swift repeat-while loops
- [PR #813](https://github.com/terryyin/lizard/pull/813) at `282a3d1605a5` — Count grouped C and C++ operands by the role of &&
- [PR #825](https://github.com/terryyin/lizard/pull/825) at `8aa0920fafa6` — Read Scala symbolic method names
- [PR #837](https://github.com/terryyin/lizard/pull/837) at `89bdfa02a13c` — Test TypeScript keyword overloads in namespace classes
- [PR #840](https://github.com/terryyin/lizard/pull/840) at `828ffa1caa8a` — Count TypeScript optional recursion with type arguments
- [PR #848](https://github.com/terryyin/lizard/pull/848) at `41dc4f587821` — Preserve enclosing ranges around nested Perl subroutines
- [PR #853](https://github.com/terryyin/lizard/pull/853) at `8c0ff714bad2` — Replace pathspec with gitmatch for file discovery
- [PR #873](https://github.com/terryyin/lizard/pull/873) at `001e0bcbf161` — Count C# switch expression arms as branches
- [PR #874](https://github.com/terryyin/lizard/pull/874) at `8f8617877562` — Count Erlang functions whose head has a guard
- [PR #875](https://github.com/terryyin/lizard/pull/875) at `9c3fcd1c8a57` — Count each Erlang argument as one parameter
- [PR #876](https://github.com/terryyin/lizard/pull/876) at `1127100c81f0` — Apply a forgive directive above a Python function to it
- [PR #877](https://github.com/terryyin/lizard/pull/877) at `3892fe72b952` — Do not let spaces change the R and PL/SQL metrics
- [PR #878](https://github.com/terryyin/lizard/pull/878) at `c45d1fcad3cc` — Honor forgive directives with a metric list or in '--' comments
- [PR #879](https://github.com/terryyin/lizard/pull/879) at `4c5bed29ee9f` — Read PHP '#' comments as comments

**Outcome:** Each member is merged, corrected, deferred with evidence, or paused
for developer approval. Merging needs green hosted checks on the exact head, the
full suite on the merged result, and a comparison with master on public code.
Timing: 12 fresh launches with an upper bound below 3% for the workloads that this
batch affects most. The contributor's own timing stands for the other languages.

**Result (2026-12-27):** 29 of the 31 pull requests are merged and #853 is
declined. #873 waits for the developer, so the story stays open.

- **Merged unchanged at the heads above:** #661, #698, #701, #704, #708, #709,
  #714, #722, #726, #736, #747, #748, #749, #767, #773, #786, #805, #812, #813,
  #825, #837, #840, #848, #874, #875, #876, #878.
- **Merged after a correction on the contributor's branch:**
  - #877 `bad62ed3`: only the R and PL/SQL readers look for spaces. The check ran
    on every token of every language.
  - #879 `84d53e46`: the first character of a PHP token selects the comment
    syntax. PHP had become 5% to 8% slower.
- **#873, C# switch expressions: ready, but its hosted run is held.** GitHub waits
  for a maintainer to press **Approve and run** on
  [run 52038705715](https://github.com/terryyin/lizard/actions/runs/52038705715).
  The head to merge is `d6bedc0d`. Two corrections remove a slowdown of up to 10%.
- **#853, pathspec to gitmatch: declined by the developer on 2026-12-27.** It fixes no result. It
  changes a runtime dependency for its license (MPL-2.0 to MIT), which the
  near-future direction does not cover. gitmatch
  has 4 releases and about 66,000 downloads a month, against 39 releases and 660
  million for pathspec, and Lizard would own about 60 lines that imitate pathspec.
  The pull request is still open on GitHub. Its author agrees about gitmatch and
  [offers](https://github.com/terryyin/lizard/pull/853) a standard-library module
  of about 70 lines instead. That is a new proposal and is not decided. The bug it
  names is real: with `*`, `!*.go` and `!*/` in `.gitignore`, git ignores
  `data/tool.py` and Lizard analyzes it.
- No comment was posted, and no pull request was closed by hand.

**Direction check:** the other 30 fix or improve existing results and change no
option, output format or public API.

**Proof:** master with #873 has the product code and tests of the tested candidate.
Full suite on Python 3.8 and the Nix Python: 5935 passed and 6 skipped (5688
before), and pep8 is clean. Master's hosted run was green after each of the first
28 merges. Master and the candidate were compared on 300 files in each of 21
languages. Results changed only in C#, Erlang, Go, Lua, PHP, PL/SQL, R, Ruby and
Scala. Users will see these changes:

- Erlang functions with a guard appear, and guard tests such as `is_list` are no
  longer reported as functions. Parameter counts follow the arity.
- R and PL/SQL have lower NLOC and token counts, because spaces do not count.
- Ruby text in heredocs is not code. Against Ruby's own parser, wrong extra
  functions fall from 97 to 59 and missing ones from 75 to 61, in 269 files.
- C# (with #873) counts each arm of a switch expression except `_`.
- Lua methods are named `a:b` and count their parameters.

**Performance:** all pull requests together, 12 fresh launches of 20 pairs, limit 3%.

| Workload, API | Change | 95% interval |
|---|---|---|
| C#, after the last correction | -0.56% | -3.09% to +2.03% |
| C#, before it | +4.56% | +2.94% to +6.19% |
| PHP | -3.65% | -5.19% to -2.08% |
| Erlang | +1.03% | -0.82% to +2.91% |
| Python, C, C++, JS and Go | +1.18% | -0.43% to +2.81% |

R, PL/SQL, Lua and Svelte had only a short screening run, which was too noisy for a
bound. Go, Kotlin, Perl, Ruby, Scala, Swift `nd`, TypeScript and C++ have the
contributor's own 12-launch bounds, all below 3%.

**Found on the way, not in this set:** an Erlang `-spec` line is reported as a
function, as before. #723 and #832 left draft after the set was frozen.

