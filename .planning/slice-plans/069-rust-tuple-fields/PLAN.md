# Keep Rust tuple indices separate in PR #858

**Identity:** SEED-091#pr-858-rust-tuple-fields

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-858-rust-tuple-fields)
and [PR #858](https://github.com/terryyin/lizard/pull/858) at
`5ef71dfe5376faf383146a8fdcf4d412924a1cee`.

## Goal and scope

Correct PR #858 so that formatting a chained tuple access never changes its
token count, then qualify the PR and decide it. Ranges, decimals and compound
assignments stay as the contributor wrote them. `1.` and `1e3` as decimals,
other languages, #703 and #861 are out.

## Current decisions

- One rule replaces the PR's lookbehind: after a `.` token, a decimal token is
  two tuple indices. `RustReader.preprocess` already tracks the last token
  across whitespace and comments, so it splits the decimal there. The decimal
  pattern then needs no context. A lookbehind cannot do this, because Python
  requires a fixed width.
- `preprocess` currently takes every token starting with `/` for a comment
  and leaves `last` unchanged. Test for `//` and `/*` instead. Otherwise
  `1. / 0.5` would split `0.5`.
- Two of the PR's tests read raw `generate_tokens` output. Read the tokens
  after `preprocess` in that file's helper. Keep their expected lists.
- `lizard_languages/rust.py` has 323 lines, over the 250-line check. Slice 1
  moves `RustStates` to `rust_states.py`, like `kotlin_states.py`. The rest
  stays: the reader, its patterns and comment flattening.
- Correct the contributor's branch (maintainer edits are allowed), without
  rewriting its history. Use a linked replacement only if that push fails.
- PR #703 also edits `RustStates` and precedes this story in the queue. If it
  is still open when this merges, #703 conflicts and loses part of its retained
  proof. Record in [its plan](../067-rust-braced-return-types/PLAN.md) then that
  its state changes belong in `rust_states.py`. This story does not wait for it.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 19 under Nix Python 3.9.11 on an Apple M4 Max. Master is
`1836ed55`, the merge is tree `25f60f6a` (`git merge-tree --write-tree
1836ed55 5ef71dfe`, no conflicts), and the candidate is that merge with the
decisions above applied as a scratch edit, since reverted.

| Consuming operation | Result |
| --- | --- |
| `analyze_file.analyze_source_code('a.rs', source)` on the five seed variants and a comment after the dot | Master 23 tokens each. Merge 23 for `t.0.1` and 21 for the others. Candidate 23 each. |
| `python lizard.py -w -T token_count=22 fields.rs` on the candidate | Warns with 23 tokens for each of the five variants. |
| Tokens after `preprocess` on the candidate | `1. / 0.5`, `1. /* c */ / 0.5`, `0.5..1.5`, `0. ..1.5`, `..=1.5` and `t .0.max(0.5)` keep their decimals. `t .0.1.0.1` gives four indices. `scale` has 29 tokens. |
| `analyze_file` on 1,945 crate files from the local Cargo registry | Names, lines, NLOC, CCN and parameters equal master's in all 26,188 functions. Token counts change in 2,427. Merge and candidate differ in one function, `test_tuple_multi_index` in both `syn` versions, which tests `tuple .0.0` and `tuple. 0.0`. |
| `python -m pytest` on the candidate, with `RustStates` moved and the test helper changed | 4,909 passed, 6 skipped. `make pep8` is clean. `rust.py` has 171 lines and `rust_states.py` 166. Before the helper change, exactly the two tuple tests failed. |
| `git grep RustStates` | Only `rust.py` uses it. |
| `gh pr view 858` | Open, mergeable, maintainer edits allowed, checks pass with web skipped. |

One screening launch each of the
[benchmark](../../../.agents/skills/lizard-process-pr/references/performance.md),
candidate before the move against master, 20 pairs, AC power, load 1.6 to 2.2:

| Corpus | Workload | 95% interval |
| --- | --- | --- |
| rayon 1.12.0, itertools 0.15.0, serde_derive 1.0.229, crossbeam-epoch 0.9.21 | `api` | −1.72% to +0.03% |
| Decimal-heavy: libm 0.2.16, rand_distr 0.5.1, num-complex 0.4.6 | `api` | −2.22% to −1.37% |
| The first corpus plus Lizard's own packages, `.rs` and `.py` files only | `cli`, `--seconds 4` | +0.12% to +1.54% |

These are screens, not the verdict. Slice 3 owns the fresh launches. The raw
evidence was temporary and is not kept.

## Ordered slices

### 1. Separate Rust states from tokenization

Type: Structure

Status: done

Change: On the PR branch, updated with current master, move `RustStates`
unchanged to `lizard_languages/rust_states.py` and import it in `rust.py`.
External behavior is unchanged. This brings `rust.py` under the size check
before slice 2 edits its tokenization.

Proof: the Rust tests pass before and after the move with no test edits.

Result, December 20: `e64cacdc`, on master `f74ce68a` merged into the PR head.
The moved class is byte-identical and the 79 Rust tests pass before and after.
The commit is local, in branch `pr-858-tuple-fields`. Pushing it to the
contributor's branch needs authority.

### 2. Keep tuple indices separate however the access is formatted

Type: Behavior

Status: done

Behavior: Given a Rust function with a chained tuple access, when Lizard
analyzes it, whitespace, a newline or a comment around the dots leaves its
token count and warnings as they are for `t.0.1`.

Proof: in `testRustNumberAndOperatorTokens.py`, the function token count is 23
for each seed variant through `analyze_file`. The spaced variants fail with 21
on the PR head. `1. / 0.5`, decimals, ranges, assignments and the 29-token
`scale` hold. Run the seed's CLI command once for the warning.

Result, December 20: `1fa990c7`, local like slice 1. The six reformatted
variants failed with 21 before the change and give 23 after it. The CLI warns
with 23 tokens. On this commit `python -m pytest` gives 4,911 passed and 6
skipped, and `make` passes. The crate comparison against `f74ce68a` repeats
the premise: 1,945 files, 26,188 functions, 2,427 token counts changed and
nothing else.

### 3. Qualify the corrected PR and decide it

Type: Behavior

Status: done

Behavior: On master, the seed's key examples give the stated counts and
warnings. PR #858 is merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion, checks and master. Repeat whatever proof
   above the changes affect, including the crate comparison if
   `lizard_languages/` differs from the candidate.
2. Run 12 fresh launches of each of the three comparisons above against
   current master, in rotation, and combine them. Each upper bound must be
   below 3%.
3. Run the full checks. Merge with the exact head SHA as guard once required
   hosted checks pass and merging is authorized.
4. Confirm the seed's examples on updated master.

Proof: the combined intervals, the full local checks, the hosted checks on the
final head, and the seed's CLI command on master.

Result, December 20: PR #858 is merged as `56c2cf59`, guarded on head
`3360c6fa`, with the developer's approval. That head merges master `d7b4af76`,
which added PR #743. On it, 4,915 tests passed with 6 skipped, `make` passed,
and the hosted checks passed with web skipped. Its production files equal the
merged ones. On `56c2cf59` the seed's variants all warn with 23 tokens, `scale`
has 29 and `1. / 0.5` keeps 12.

Timing moved to a cloud session at the developer's request, because the Mac
was busy: Linux, 4 cores, Python 3.13.18, load about 1.0, `d7b4af76` against
`3360c6fa`, the three corpora above checked by hash. All 36 launches were
valid and none was replaced.

| Corpus | Change | Combined 95% interval |
| --- | --- | --- |
| Ordinary crates, `api` | +1.52% | +0.74% to +2.30% |
| Decimal-heavy, `api` | −0.49% | −1.38% to +0.40% |
| Mixed, `cli` | +1.19% | +0.19% to +2.19% |

Condition: a quiet host on AC power with nothing else running, about 80
minutes for the launches. Check with `uptime` and `pmset -g batt`. On a busy
host, defer the measurement and continue the other checks.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/*[Rr]ust*.py
nix develop -c python -m pytest
nix develop -c make
```

The focused run serves slices 1 and 2. The full runs belong to slice 3 and are
required by [AGENTS.md](../../../AGENTS.md) and the PR process.

## Plan review

Slice-plan refinement was not needed: the slices follow one rule and have
separate proof loops. Review found no remaining slice-specific concerns.

## Execution complete

Product advice: no change. The splitting rule has one home in the reader, the
tests observe it through `analyze_file`, and the timing meets the story's
bound. The next Rust corrections, PRs #703 and #861, edit `RustStates` in its
new module.
