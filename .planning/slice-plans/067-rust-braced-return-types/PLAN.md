# Accept the Rust braced signature fix

**Identity:** SEED-091#pr-703-rust-braced-return-types

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-703-rust-braced-return-types)
and [PR #703](https://github.com/terryyin/lizard/pull/703) at
`b0914b619dcddc27affdb7796b5410a4c1bc184e`.

## Goal and scope

Decide PR #703 on its current head. Rust users should see complete functions
when signatures hold braces or attributes, at no measurable cost. The
contributor's head meets the story as it stands, so no correction is planned.
`Token![fn]`, `>>=` closing generics, #858 and #861 are out.

## Current decisions

- Accept the contributor's head. It fits the near-future direction: it fixes
  existing metrics and changes no external signature.
- Keep `_rust_tokens`. For files containing `#` it replaces the shared
  `tokens_from_matches` loop, so tokens still pass through one loop. It
  reuses `compiled_token_pattern` and `tokens_from_matches`.
- Do not reduce the PR to its signature state changes. That variant met the
  seed's original outcomes but failed five contributed tests. With
  `-> Tag<{ #[allow(unused)] { 1 } }> {` it reported no functions at all,
  where master still reports both.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no merge or comment authority.
- The merge takes `lizard_languages/rust.py` from 323 to about 465 lines. If a
  confirmed defect needs an owned edit there, first separate `RustStates` and
  its match handling from tokenization, keeping the reader import and
  registration stable. Accepting the contributor's head needs no such edit.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 19 under Nix Python 3.9.11 on an Apple M4 Max, in
`git archive` exports of master `35d69fd8` and of merge tree `1ad8d273`
(`git merge-tree --write-tree 35d69fd8 b0914b61`, no conflicts).

| Consuming operation | Result |
| --- | --- |
| `analyze_file.analyze_source_code('a.rs', source)` on the seed's examples | All as the seed states on the merge. On master `header` is 3–3 with CCN 1, the other signatures end on their first line and `#[inline] fn f` is missing. |
| `python -m pytest` on the merge | 4,882 passed, 6 skipped, including the 100 Rust tests. |
| `analyze_file` on 1,945 crate files from the local Cargo registry | No errors. 559 of about 26,200 functions differ, in 60 files. A sample was read against the source, covering every function that appears or disappears outside test modules, and all were corrections, mostly functions master ended early at `if #[cfg(...)] {` and parameters after an attribute. `ndarray`'s `powi` disappears because it is a bodyless macro entry, and `pow2` after it is now found. |
| `FileAnalyzer` with `ns`, `nd` and `cognitive` on four controls | Same-line attribute, `if #[cfg]`, attributed parameter and `header` all give complete functions and an intact next function. |
| `gh pr checks 703` at `b0914b61` | build and ci-proof pass, web skipped, mergeable. |

Paired runs of the [benchmark](../../../.agents/skills/lizard-process-pr/references/performance.md),
20 pairs each, run serially on AC power at a load of 1.6 to 3.3 on that host:

| Corpus | Workload | 95% interval |
| --- | --- | --- |
| 119 snippets from the PR's Rust tests | `api` | −1.46% to +0.88% |
| same | `api-parameters` | −1.13% to +0.36% |
| Ordinary: rayon 1.12.0, itertools 0.15.0, serde_derive 1.0.229, crossbeam-epoch 0.9.21 | `api` | −4.41% to −3.11% |
| same | `api-parameters` | −2.33% to −1.41% |
| Attribute-heavy: snafu 0.9.2, serde 1.0.229, bytemuck 1.25.2, safe_arch 0.7.4 | `api` | −2.07% to −1.29% |
| same | `api-parameters` | −4.63% to −3.24% |
| Mixed: the ordinary crates plus Lizard's own packages and tests | `cli`, `--seconds 4` | −1.15% to −0.34% |

The first CLI run stopped on a file that is not UTF-8. The result above is
from the rerun without the three undecodable files. The contributor's own
Python 3.13 figures also stay below 3%, at most +1.89%. The raw evidence was
temporary and is not kept.

PR #858 merged first, as `56c2cf59`. It moved `RustStates` unchanged to
`lizard_languages/rust_states.py`, so this PR's state changes belong there.
Its proof and timing must be renewed on that merge.

## Ordered slices

### 1. Accept the qualified fix for braced Rust signatures

Type: Behavior

Status: done

Behavior: When a Rust signature holds braces or an attribute, Lizard on
master reports the whole function with its decisions and the functions after
it. PR #703 is merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion, checks and master. If `lizard.py`,
   `lizard_core/`, `lizard_languages/`, `lizard_ext/` and the Rust tests in the
   new merge match the trees above, reuse the table's results. Otherwise
   repeat the proof the change affects.
2. Review the complete diff against the current decisions. A confirmed defect
   gets a failing example and a small correction on the contributor's branch
   (maintainer edits are allowed) if it fits this slice. Otherwise the PR
   stays open with a linked correction.
3. On the final merge run the full checks below. Merge with the exact head SHA
   as guard once required hosted checks pass and merging is authorized.
4. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: the seed's key examples on the merged revision, the contributed Rust
tests, and the benchmark bounds. They discriminate: on master `header` gives
3–3 with CCN 1 and `#[inline] fn f` is absent.

Result, December 21: PR #703 is merged as `742333ff`, guarded on head
`7708c1c7`, with the developer's approval. That head is ours, pushed to the
contributor's branch: it merges master `56c2cf59` and puts the contributor's
`RustStates` changes, unchanged, into `rust_states.py`. Code and tests on
master equal the tested tree `5fce6698`.

- `python -m pytest`: 4,942 passed, 6 skipped. `make`: exit 0. Hosted build
  and ci-proof passed at `7708c1c7`, web skipped.
- The seed's examples give the stated results on `742333ff`. With #858, an
  attribute or a braced return type before tuple fields also reads correctly.
- On the 1,945 crate files, every function's name, lines, CCN and parameters
  match the reviewed head `b0914b61`. The same 53 files differ from master in
  these.

Timing, 12 fresh launches per comparison of `56c2cf59` with the tested tree,
Python 3.9.11 on this host. The snippets are now 129, because #858 added Rust
tests.

| Corpus | Workload | Change | Combined 95% interval |
| --- | --- | --- | --- |
| Snippets | `api` | +0.79% | −0.22% to +1.82% |
| Snippets | `api-parameters` | +1.00% | −0.25% to +2.26% |
| Ordinary | `api` | −1.01% | −1.80% to −0.21% |
| Ordinary | `api-parameters` | −0.76% | −1.36% to −0.16% |
| Attribute-heavy | `api` | 0.00% | −0.79% to +0.79% |
| Attribute-heavy | `api-parameters` | −0.77% | −1.70% to +0.17% |
| Mixed | `cli` | +0.45% | −0.04% to +0.94% |

All seven pass. The host was busy, so the rule written before the set replaced
101 launches: 66 for host load, 27 for another benchmark and 8 for an invalid
report, none for its result. Earlier sets, stopped for load or a changed
master, are not counted.

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/*[Rr]ust*.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process. `make` has not been run on this merge yet. Repeat a benchmark only if
production code changed. It needs a quiet host on AC power with nothing else
running, 20 pairs and batches over one second. A busy host leaves the result
inconclusive.

## Plan review

Slice-plan refinement was not needed: one PR decision with one proof loop.
Review found no remaining slice-specific concerns.

## Execution complete

Product advice: no change. The fix has one owner for signatures
(`RustStates`) and one for attributes (the reader's tokens), and the tests
observe both through `analyze_file`. PR #861 is the next change to
`RustStates` and should recheck this story's examples. `rust.py` is now 279
lines, so the next owned edit there needs the file-size decision first.
