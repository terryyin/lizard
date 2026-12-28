---
id: SEED-104
status: active
scope: one story
---

# SEED-104 — Skip the files that git ignores

<a id="gitignore-as-git"></a>

### Skip the files that git ignores

**Identity:** SEED-104#gitignore-as-git

**Goal:** Lizard analyzes the files that git keeps, and skips those that the
`.gitignore` in the given path makes git ignore.

**Beneficiary:** Lizard users whose `.gitignore` starts with `*` and lists what to
keep, as in GitHub's own `Go.AllowList.gitignore`.

**Source:** [PR #853](https://github.com/terryyin/lizard/pull/853). Its author offers
a module of about 70 lines that uses only the standard library, in place of
`pathspec`. The [reply](https://github.com/terryyin/lizard/pull/853#issuecomment-8137789977)
accepts the offer and lists what the update needs. Wait for that update.

**Key example:** given `*`, `!*.go` and `!*/` in `.gitignore`, when Lizard scans the
directory, then it analyzes `data/a.go` and skips `data/tool.py`. Today it analyzes
both.

**Scope:** matching of the one `.gitignore` that Lizard reads today. Lines that
cannot be parsed still do not break the scan, and `--no-gitignore` does not change.
Other `.gitignore` files below the given path are not included.

**Evidence (2026-12-28):** matchers against `git check-ignore` 2.50.1 on 317 GitHub
templates and 900 combinations of common rules, 35,139 paths.

| Matcher | Templates that differ | Combinations that differ |
|---|---|---|
| Today, `PathSpec` 0.12.1 and 1.1.1 | 7 and 6 | 170 and 170 |
| `GitIgnoreSpec` 0.12.1 and 1.1.1 | 3 and 2 | 118 and 127 |
| A throwaway standard-library matcher of 54 lines | 0 | 0 |

The throwaway matcher misses one case outside that sample: for
`build**/generated.py` git also ignores `build-debug/lib/generated.py`, against its
own documentation.
