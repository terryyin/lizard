# 086 — Skip the files that git ignores

**Source:** [Skip the files that git ignores](../../seeds/SEED-104-gitignore-as-git.md#gitignore-as-git)

**Identity:** SEED-104#gitignore-as-git

## Goal and scope

Lizard analyzes the files that git keeps and skips those that the `.gitignore` in
the given path makes git ignore. The story delivers this by accepting
[PR #853](https://github.com/terryyin/lizard/pull/853) once it meets the
[reply](https://github.com/terryyin/lizard/pull/853#issuecomment-8137789977), with
corrections on the contributor's branch where it does not. Every slice follows
`.agents/skills/lizard-process-pr/SKILL.md`.

Excluded: other `.gitignore` files below the given path, `.git/info/exclude`, the
global excludes file, and any change to `--no-gitignore` or to which `.gitignore`
Lizard reads.

Assumption: the PR head stays at `da7d7347`. A moved head reopens the premises
below that name it.

## Outside-in proof

| Promise | Slice | Proof |
|---|---|---|
| The seed's seven key examples | 1 | The CLI on real directories, candidate against master, compared with `git check-ignore --no-index` |
| Git is the reference beyond the examples | 1 | A fresh comparison with `git check-ignore` on GitHub's templates and rule combinations, zero differences |
| A line that git cannot use matches nothing and breaks nothing | 1 | The `bin\Debug\` example, and `test/testFilesFilter.py` on the candidate |
| `--no-gitignore` and the first `.gitignore` do not change | 1 | The `--no-gitignore` runs of the examples, and the first-`.gitignore` test in `test/testFilesFilter.py` |
| `pathspec` leaves `setup.py`, `requirements.txt` and both lock files | 1 | A search of the candidate tree for `pathspec`, and a wheel built from it that requires only `pygments` |
| The tests do not need `git` | 1 | `test/testFilesFilter.py` passes with `git` off `PATH` |
| The CLI is not materially slower | 2 | Paired `cli` benchmark on range-v3, several fresh launches |
| Python 3.8 works | 4 | The `build (ubuntu-24.04, 3.8)` job on master after the merge |
| The change is on master | 4 | The merge commit on `origin/master`, and the key example on a fresh checkout of it |

Local gates: `AGENTS.md` requires `nix develop -c python -m pytest` before a change
is complete, and `lizard-process-pr` requires that and `nix develop -c make` on a
corrected candidate. Nix entries in one checkout run one at a time.

## Architecture

File discovery in `lizard_core/file_discovery.py` is the one owner of `.gitignore`
matching. The candidate replaces its `pathspec` matcher with
`lizard_core/gitignore_rules.py` and adds no second matcher. Slice 1 checks that
nothing else in the candidate tree still matches `.gitignore` rules. No Accepted
ADR bears on this change, and the project has no North Star. The update takes
`test/testFilesFilter.py` over the file-size check. The developer allowed this for
this PR on 2026-12-30, so the file stays whole.

## Decisive premises

Observed on 2026-12-28 in this workspace, with the candidate as a `git archive`
export of `da7d7347` and Python 3.9.11 from `nix develop`.

| Premise | Consumer | Observation | Result |
|---|---|---|---|
| Master shows the defect | 1 | `lizard.analyze` on a real directory with `*`, `!*.go`, `!*/` at `d2d2c780` | Analyzes `data/a.go` and `data/tool.py` |
| The candidate meets the key examples | 1 | The same call on the export, all seven examples, with and without `--no-gitignore` | All match `git check-ignore --no-index` 2.50.1 |
| The candidate's own tests pass | 1 | `python -m pytest test/testFilesFilter.py` in the export | 21 passed |
| The PR merges into master | 4 | `git merge-tree --write-tree origin/master da7d7347` | Clean. The head contains `493bebb5` |
| Hosted checks are green at the head | 4 | `gh pr view 853 --json statusCheckRollup` | `changes`, `build (ubuntu-24.04, 3.13)`, `web`, `ci-proof` succeeded |
| Python 3.8 has no route before the merge | 4 | `.github/workflows/python-app.yml` lines 36–42; `python3.8`, `uv` and `pyenv` are absent; the Docker daemon is down | 3.8, 3.14 and Windows run only on a push to master, or Windows with the `ci:windows` label |
| The benchmark runner has a `cli` workload | 2 | `paired_benchmark.py --help` | `--workload {api,api-parameters,cli}` |

Unverified: that a maintainer push reaches the contributor's branch.
`maintainerCanModify` is true, which is presence only. Slice 3 observes it with a
divergent dry-run before its first correction and names the fallback.

## Slices

### 1. The update matches git and meets the reply
Type: Behavior
Status: done
Proof: the evidence packet at `.planning/evidence/pr-853/`, the example runs, the comparison counts, and the list of findings in this plan.

Behavior: given PR #853 at `da7d7347` → when the review captures the packet, records
the direction verdict, runs the key examples and the reply's points 1 to 6 against
master and the candidate, repeats a comparison with `git check-ignore` on GitHub's
templates and on rule combinations drawn with a seed other than 853, and reads the
whole of `gitignore_rules.py`, the `auto_read` change and their consumers → then
this plan lists each finding that needs correction, with its reproducer, or states
that there is none. The reading also covers Python 3.8 syntax and library use, and
names anything a Windows run could meet.

### 2. The CLI is not materially slower than master
Type: Behavior
Status: done
Proof: `paired_benchmark.py --workload cli` output files under `.planning/evidence/pr-853/`, with each launch's interval recorded here.

Behavior: given master and the candidate as separate checkouts, and range-v3 at
`fe8e14a2` as the frozen corpus with its 246-line `.gitignore` → when the paired
`cli` benchmark runs in at least three fresh launches → then every launch's 95%
upper slowdown bound is below 3%, and both sides select the same files. A miss is
a finding for slice 3. The check needs a quiet machine on AC power; the runner
records host load, and a launch under visible load is repeated, not counted.

### 3. Findings are corrected on the contributor's branch
Type: Behavior
Status: done
Proof: for each finding, its reproducer failing before and passing after; then `nix develop -c python -m pytest` and `nix develop -c make` on the corrected head, and a rerun of any slice 1 or 2 proof that the correction touches.

Behavior: given findings from slices 1 and 2 → when each is corrected with a test
through `get_all_source_files` or the CLI and pushed to
`AbdelrahmanHafez:refactor/gitmatch-file-discovery` without a force-push → then the
PR head holds the corrections and its hosted checks are green. With no findings
this slice is done without a change. A divergent dry-run push comes first. If it
shows no write path, or the corrections exceed 15 active minutes, the findings go
to the contributor in a review comment and the story waits for the next update.

### 4. The change is on master and green on every supported Python
Type: Behavior
Status: done
Proof: the merge commit on `origin/master`; the master run of `python-app.yml` green for 3.8, 3.13 and 3.14 on Ubuntu and Windows; the first key example on a fresh checkout of master; the acknowledgement comment URL.

Behavior: given a qualified head with green hosted checks → when the PR is merged
with the exact head SHA as guard → then master analyzes `data/a.go` and skips
`data/tool.py`, the master CI run is green on all its jobs, and the PR carries one
acknowledgement that names any material correction. A red 3.8 or Windows job is a
CI repair on master, owned by this slice.

## Current decisions

- This plan uses Trunk Mode (`--trunk`). The product change reaches master through
  the hosted merge of the contributor's branch, so local commits hold only planning
  records.
- "Not materially slower" means a 95% upper slowdown bound below 3% in each fresh
  launch, the bound `references/performance.md` already uses. The description's
  cost at 400 directory levels is not a workload of this story.
- `bin\Debug\` no longer hides `bin/Debug/`. The reply makes git the reference, and
  git reads the backslashes as escapes.
- The merge and the PR comments are external actions. They need the execution
  instruction to authorize them, as `lizard-process-pr` section 5 requires.
- Python 3.8 is proved on master after the merge, as the workflow intends.

## Learnings

Slice 1 (2026-12-28), candidate `da7d7347` against master `a467c965`:

- Direction: within. The PR improves existing `.gitignore` filtering and adds no
  option or output.
- All seven key examples match git on the CLI. Points 1 to 6 of the reply are met,
  except for F1 under point 1. The wheel requires only `pygments`, and the
  candidate's 21 tests pass with `git` off `PATH`.
- An independent comparison with `git check-ignore --no-index` 2.50.1, seed
  20261228, found no difference: 317 templates, 1,500 combinations, 6,000
  adversarial rule sets and 26,363 short single rules, 3,101,430 paths. Master
  differs on 18 templates and 639 combinations.
- Early evidence for slice 4: the candidate's tests pass on Python 3.8.16 on macOS.
  Nothing ran on Windows.

**F1, needs correction.** Lizard decodes the `.gitignore` as text in the encoding of
the locale, and drops bytes that are not UTF-8 when that fails. Git compares bytes.
Master does the same. Reproducers:

- `café/` in UTF-8, with `PYTHONUTF8=0 LC_ALL=en_US.ISO8859-1`: Lizard analyzes
  `café/a.py`, and git ignores it. Python before 3.15 on Windows has such a default
  encoding.
- `*` and the byte `E9`, in a UTF-8 locale: Lizard reads `*` and analyzes nothing,
  and git keeps `a.py`.

Correction: read the file as UTF-8 with `surrogateescape`, which the matcher already
turns back into bytes. Slice 2 measures the head with this correction, so that the
timing holds for the code that is merged.

Slice 2 (2026-12-28), master `a467c965` against the candidate with the correction,
the product code of PR head `8a1c0529`:

- `paired_benchmark.py --workload cli` on range-v3 `fe8e14a2`, 12 launches fixed in
  advance as `references/performance.md` asks: the candidate takes 2.25% less time,
  95% interval -2.50% to -2.00%. The highest upper bound of a launch is -0.88%,
  against the limit of 3%.
- Both sides select the same 606 files and print the same output.
- The machine was on AC power but not quiet: `fseventsd` used one core in every
  launch, and other processes in some. It was no quieter on 2026-12-30, so no launch
  was repeated. The load reaches both sides of each pair, and no bound is near 3%.

Slice 3 (2026-12-30), PR head `8a1c0529`, pushed without force on `da7d7347`:

- F1 is corrected in `file_discovery.py` and `gitignore_rules.py`. Names need
  `os.fsencode` too: the UTF-8 read alone breaks the match in a Latin-1 locale on
  Linux. `test/testFilesFilter.py` holds a UTF-8 rule, a rule with a byte that is not
  UTF-8, and a name in a Latin-1 locale. Each failed before the correction.
- The full suite passes (5977 passed, 6 skipped), and so does `make`. The comparison
  with git still has no difference, also in a Latin-1 locale. Hosted checks are green.
- A NUL byte in a rule still differs: git ends the rule there.

Slice 4 (2026-12-30): PR #853 is merged as `7b84cf54`, with head `8a1c0529` as guard.

- [The master run](https://github.com/terryyin/lizard/actions/runs/52666341198) of the
  merge commit is green on Python 3.8, 3.13 and 3.14, on Ubuntu and Windows.
- On a fresh checkout of the merge commit, the CLI analyzes `data/a.go` and skips
  `data/tool.py`. With `--no-gitignore` it analyzes both.
- [The acknowledgement](https://github.com/terryyin/lizard/pull/853#issuecomment-8207972727)
  names the correction.

## Story obligations

### G1. A NUL byte in a rule
Reported: slice 1 — "A NUL byte in a rule: git cuts the rule there, Lizard does not."
Story clause: "Git is the reference for the one `.gitignore` that Lizard reads today"
Disposition: no user cost "Lizard analyzes the files that git keeps": a `.gitignore` is a text file, and no editor or template puts a NUL byte in a rule.

## Concern evidence

Slice-plan refinement was not needed: four slices, each with one outcome and one
proof loop, and no cumulative design question, because the code under review is
the contributor's one matcher. This review identified no remaining slice-specific
concern. Slice 3's write path is bounded inside that slice, with its fallback.

## Execution complete

Product advice: no change. The merged matcher meets the goal and every key example,
and removes a dependency. The retrospective found no correction to plan.
