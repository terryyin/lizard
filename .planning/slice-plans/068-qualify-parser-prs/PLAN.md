# Qualify the remaining parser fixes on a quiet host

**Identity:** SEED-094#qualify-parser-prs

**Source:** [Story and examples](../../seeds/SEED-094-parser-review.md#qualify-parser-prs),
[PR #696](https://github.com/terryyin/lizard/pull/696) at
`a2339b6f66995749b84226eb8e4365bcbd95c96e` and
[PR #831](https://github.com/terryyin/lizard/pull/831) at
`4ea86d3e5aa9a1fe88ea4bc6a002732d66bc3a93`.

## Goal and scope

Decide both PRs on their current heads. Behavior is settled below, so what
remains is a timing verdict that can be relied on, then the merge. #770, #822
and other Kotlin work are out.

## Current decisions

- Accept both contributors' heads if their timing passes. Both fix existing
  metrics and change no external signature, so they fit the near-future
  direction.
- #696 now excludes `super` through the JavaScript language profile. Shared
  ternary handling has no dependency on the TypeScript reader, which settles
  the question from the December review.
- #831 is the one solution for the Kotlin defect. #808 is superseded once
  #831 lands.
- The limit is 3%, the runner's default and the one used for the sibling PR
  stories. Judge it from 12 fresh launches per comparison, as
  [performance qualification](../../../.agents/skills/lizard-process-pr/references/performance.md#judge-a-bound-from-fresh-launches)
  requires. The single launches below are screening only.
- The PRs share no production file, so either can merge first. After the first
  merge, the second is measured against the new master.
- #831 and [plan 066](../066-kotlin-expression-bodies/PLAN.md) for #770 both
  change the Kotlin reader. They merge cleanly and pass together today.
  Whichever lands second rechecks both stories' examples.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  This preparation grants no authority to merge, comment or close a PR.
- `lizard_ext/lizardnd.py` (287 lines), `test/testNestingDepth.py` (335) and
  `test/test_extensions/testCognitiveComplexity.py` (1,743) are already over
  the file size check. Accepting the contributors' heads needs no edit of ours
  there. If a correction does, first move the nesting context in `lizardnd.py`
  to its own module, or put new tests in a focused module.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 19 under Nix Python 3.9.11 on this host, in `git archive`
exports of master `520844b4` and of `git merge-tree --write-tree` results, all
without conflicts: #696 `fd2ce4c9`, #831 `30f1733b`, both `219df87d`.

| Consuming operation | Result |
| --- | --- |
| `FileAnalyzer(get_extensions(["cognitive"]))` on the story's JS/TS and Java examples | `supports` goes from 0 to 1 in `.js`, `.ts`, `.jsx`, `.tsx`, `.vue` and `.svelte`. The next function keeps its value. Both Java wildcard methods stay at 0. |
| `FileAnalyzer(get_extensions(["nd"]))` on the story's Kotlin examples | 1 becomes 2, also with `#if` lines around it. The following `if` gives 1 and the empty function 0. |
| `python -m pytest` on each merge | #696: 4,877 passed. #831: 4,902. Both: 4,903. Each with 6 skipped. |
| `make` on both together | Exit 0. |
| `python -m pytest` on both plus #770 (`7e84e582`), and on both plus #822 (`a04c541f`) | No conflicts. 4,950 and 4,918 passed. The Kotlin examples keep their results. |
| `KotlinReader.generate_tokens` and plain metrics on 3,366 Kotlin files, master against #831 | Identical. |
| `nd` on the same Kotlin files | 725 of 21,888 functions change, in 359 files. Nothing but depth changes. About 35 were read against the source, including the largest shifts, and all were corrections: `do` bodies now count, and braceless sibling `if`s no longer stack. |
| `nd` on 1,817 JS/TS and 297 Java files with #831; `cognitive` on those and the Kotlin files with #696 | Identical. The sources contain no JS/TS case that #696 corrects. |
| `gh pr checks` at both heads | build and ci-proof pass, web skipped, mergeable. Maintainer edits are allowed on both. |

One screening launch each, 20 pairs, run serially on AC power at a load of 1.5
to 3.5. All batches were over one second.

| PR | Corpus | Workload | 95% interval |
| --- | --- | --- | --- |
| #696 | jsts | `api`, `cognitive` | −0.48% to +0.53% |
| #696 | java | `api`, `cognitive` | +1.80% to +2.76% |
| #696 | mixed | `cli`, `cognitive` | +0.32% to +1.40% |
| #831 | kotlin | `api`, `nd` | +0.52% to +1.86% |
| #831 | kotlin | `api` | −9.73% to −8.99% |
| #831 | jsts | `api`, `nd` | −0.57% to +0.81% |
| #831 | mixed | `cli`, `nd` | −0.29% to +1.35% |

**Unverified until the slices run:** the 12-launch verdicts. Launch means for
one comparison have differed by almost 5 points before, so any of these could
still miss. Java with #696 is the closest to the limit.

### Rebuild the corpora

The exports and corpora were temporary. Download these tags from
`https://codeload.github.com/<repo>/tar.gz/refs/tags/<tag>` (SHA-256 prefixes
of the archives as fetched):

| Set | Files | Sources |
| --- | --- | --- |
| kotlin (`.kt`, `.kts`) | 3,366 | `square/okio` parent-3.9.0 `a729a40f29f480ed`, `Kotlin/kotlinx.coroutines` 1.8.1 `54b8ed7c70a7597b`, `ktorio/ktor` 2.3.12 `0c9375bac5f51bb4` |
| jsts (`.js`, `.ts`, `.jsx`, `.tsx`, no `.min.js`) | 1,817 | `axios/axios` v1.7.7 `3d2ab8c572728232`, `Automattic/mongoose` 8.7.0 `34aa5f1f1f7d51c1`, `vitejs/vite` v5.4.8 `2f738c473229bda4` |
| java (`.java`) | 297 | `google/gson` gson-parent-2.11.0 `29eaca60adf107a0`, plus okio and coroutines |

Leave out files that are not UTF-8. Place each repository at
`<set>/<okio, coroutines, ktor, axios, mongoose, vite or gson>/<archive path>`
and sort by full path. For timing, take every 5th kotlin file (674), 8th jsts
file (228) and 2nd java file (149), starting with the first. The mixed set is
every 15th kotlin, 24th jsts and 6th java file (351 in all).

## Outside-in proof

| Promise | Owner and proof |
| --- | --- |
| JS/TS `super` ternary counts 1, Java wildcards add nothing | Slice 1: story examples through `FileAnalyzer` on the merged revision |
| #696 does not slow ordinary analysis | Slice 1: three combined intervals |
| Kotlin nested `if` depth, sibling and following function | Slice 2: story examples through `FileAnalyzer` on the merged revision |
| Kotlin tokens unchanged | Slice 2: token comparison above, repeated if `kotlin.py` or `token_pattern.py` changed |
| #831 does not slow ordinary analysis | Slice 2: four combined intervals |
| One solution for #831 and #808 | Slice 2: #808 recorded as superseded |

The examples discriminate: master gives 0 for the ternary and 1 for the Kotlin
function.

## Ordered slices

### 1. Decide the JS and TS `super` ternary fix

Type: Behavior

Status: done

Behavior: When a JS or TS conditional branch starts with `super`, Lizard
counts one cognitive decision, and analysis stays within the limit. #696 is
merged, or stays open with a reproducible reason.

1. Refresh the head, discussion, checks and master. Reuse the results above
   where `lizard.py`, `lizard_core/`, `lizard_languages/`, `lizard_ext/` and
   the tests they use still match. Otherwise repeat the affected proof.
2. Review the whole diff against the current decisions.
3. Run 12 launches of each of the three #696 comparisons, rotating through
   them, and combine each set. About 50 minutes of machine time.
4. If all pass, run the full checks on the final merge. Merge with the exact
   head SHA as guard once hosted checks pass and merging is authorized.
   Confirm the examples on updated master.

Proof: the story's JS/TS and Java examples and three `passes` verdicts.

### 2. Decide the Kotlin branch depth fix

Type: Behavior

Status: done

Behavior: When a Kotlin `if` sits inside an `else if`, Lizard reports depth 2,
the next statement and function start at their own depth, and analysis stays
within the limit. #831 is merged, or stays open with a reproducible reason.

Follow slice 1's steps with the four #831 comparisons, about an hour of machine
time. If #770 or #822 landed first, also rerun its examples. After a confirmed
merge, record #808 as superseded, and close it only with authority.

Proof: the story's Kotlin examples and four `passes` verdicts.

## Qualification results

Measured December 19 from 16:47 to 19:02, 12 launches per comparison on this
host, with the rebuilt corpora at the recorded hashes and counts. No launch was
replaced or added. Master was `4e1e0910`, whose production code and tests equal
`520844b4`. #831 was measured against master plus #696, the master it enters
if #696 merges first.

| PR | Corpus | Workload | Change | Combined 95% interval | Verdict |
| --- | --- | --- | --- | --- | --- |
| #696 | jsts | `api`, `cognitive` | +0.60% | −0.75% to +1.97% | `passes` |
| #696 | java | `api`, `cognitive` | −0.14% | −1.55% to +1.30% | `passes` |
| #696 | mixed | `cli`, `cognitive` | −0.14% | −0.37% to +0.10% | `passes` |
| #831 | kotlin | `api`, `nd` | +0.18% | −0.61% to +0.98% | `passes` |
| #831 | kotlin | `api` | −8.98% | −9.50% to −8.46% | `passes` |
| #831 | jsts | `api`, `nd` | +0.13% | −0.41% to +0.66% | `passes` |
| #831 | mixed | `cli`, `nd` | +0.20% | +0.02% to +0.38% | `passes` |

- The host was not fully idle. A dashboard preview used about one of 16 cores
  throughout, and 27 of the 84 launches overlapped another process above 50%
  of a core, mostly Spotlight. They stay in the verdicts. Without them, every
  upper bound is still at most 1.61%.
- The story examples give the expected values on master, each merge and both.
- `python -m pytest` on master plus #696 (tree `15704628`): 4,877 passed. On
  both (tree `99691774`): 4,903 passed. Each with 6 skipped. `make` on both:
  exit 0.
- Both diffs were reviewed against the current decisions with no finding.
- At 19:02 both PRs were open at the recorded heads, mergeable and clean.

**Disposition:** merged December 19 with the developer's approval, each with
its exact head as guard. #696 is merge `0652418f` and #831 is merge `a835e6fa`.
Master's tree after each merge equals the tree measured and tested above
(`15704628`, then `99691774`). The story examples give the expected values on
merged master. #808 is closed as superseded, with a
[comment](https://github.com/terryyin/lizard/pull/808#issuecomment-7868399239)
pointing to #831. #770 is now the later Kotlin change, so its landing rechecks
this story's Kotlin examples.

## When a comparison does not pass

- `confirmed-slowdown`: profile, then correct it on the contributor's branch if
  it fits the slice, and measure again. For #696 on Java, start with the
  ternary lookahead in `lizard_ext/cognitive_actions.py`, now read through the
  counter instead of a module constant. Otherwise leave the PR open with a
  linked correction.
- `inconclusive`: the PR stays open and the gate stays pending. Do not add
  launches to the set.
- The other PR's decision does not wait.

## Verification

Before each launch check `uptime`, `pmset -g batt` and
`ps -A -o %cpu,comm -r | head`. Wait while another benchmark, build or browser
suite runs, and leave other processes alone. Give every launch its own `--out`.
Omit `--extension` for the plain Kotlin comparison.

```sh
nix develop -c python .agents/skills/lizard-process-pr/scripts/paired_benchmark.py \
  --baseline "$exports/master" --candidate "$exports/$merge" \
  --corpus "$timing/$set" --workload "$workload" --extension "$extension" \
  --out "$evidence/$name-$launch.json"
nix develop -c python .agents/skills/lizard-process-pr/scripts/combine_launches.py \
  "$evidence/$name"-*.json
nix develop -c python -m pytest
nix develop -c make
```

[AGENTS.md](../../../AGENTS.md) and the PR process require the full runs. Keep
raw output in the ignored `.planning/evidence/`.

## Plan review

Slice-plan refinement was not needed: each slice is one PR decision with one
proof loop. Review found no remaining slice-specific concerns. A missed limit
has its own path above.

## Execution complete

Product advice: no change to direction, priorities or the queue. Review found
no correction to make. #770 (plan 066) now lands after #831, so its
qualification should recheck the Kotlin nesting examples from this story.
