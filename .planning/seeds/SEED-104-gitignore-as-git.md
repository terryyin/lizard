---
id: SEED-104
status: active
scope: one story
---

# SEED-104 — Skip the files that git ignores

<a id="gitignore-as-git"></a>

### Skip the files that git ignores

**Identity:** SEED-104#gitignore-as-git
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/086-gitignore-as-git/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"6e60675a544a45414c46ccd7aa92071098ea0f0e500799ce156a996ebbeaeb41","plan":"225e9afad7a18b672930ae2332262933442f671077f62cbf090678237f4bb2d8"}}
```

**Goal:** Lizard analyzes the files that git keeps, and skips those that the
`.gitignore` in the given path makes git ignore.

**Beneficiary:** Lizard users whose `.gitignore` starts with `*` and lists what to
keep, as in GitHub's own `Go.AllowList.gitignore`.

**Source:** [PR #853](https://github.com/terryyin/lizard/pull/853). The
[reply](https://github.com/terryyin/lizard/pull/853#issuecomment-8137789977) accepts
a matcher in the standard library in place of `pathspec` and lists what the update
needs. The update arrived on 2026-12-28 at head `da7d7347`: a module of 162 lines,
`lizard_core/gitignore_rules.py`, with its hosted checks green.

**Scope:** Lizard accepts PR #853 once it meets the reply, with corrections on the
contributor's branch where it does not. The work follows `lizard-process-pr`.

Required behavior:

- Git is the reference for the one `.gitignore` that Lizard reads today, also where
  git differs from its documentation. The description gives the comparison with
  `git check-ignore`.
- A line that git cannot use matches nothing. It does not break the scan or the
  other rules.
- `--no-gitignore` and the use of the first `.gitignore` in the given paths do not
  change.
- `pathspec` leaves `setup.py`, `requirements.txt` and both lock files.
- Python 3.8 works.
- The tests do not need `git`.
- The CLI is not materially slower than master on a large project.

Scope limits: other `.gitignore` files below the given path, `.git/info/exclude`
and the global excludes file are not included.

Boundary assumption: the description reports a slower scan for paths 400 levels
deep, 297 ms against 26 ms, and none at 26 levels. Qualification judges this on
real projects, where such depth does not occur.

**Key examples:** each is what `git check-ignore` 2.50.1 answers.

- Given `*`, `!*.go` and `!*/`, when Lizard scans the directory, then it analyzes
  `data/a.go` and skips `data/tool.py`. Today it analyzes both.
- Given `build/` and `!build/keep.py`, then it skips `build/keep.py`, because its
  directory is ignored.
- Given `snapshot[[:digit:]].py`, then it skips `snapshot1.py` and `snapshot2.py`
  and analyzes `snapshotd].py`.
- Given `snapshot[\/[:digit:]].py`, then it skips `snapshot1.py`.
- Given `node_modules/` and `bin\Debug\`, then it skips `node_modules/file.js` and
  analyzes `bin/Debug/a.c` and `useful.cpp`. Today it skips `bin/Debug/a.c`,
  because it reads the backslashes as `/`. Git reads them as escapes.
- Given `build**/generated.py`, then it skips `build-debug/lib/generated.py`.
- Given any `.gitignore` and `--no-gitignore`, then it analyzes all source files.

**Plan:** [086-gitignore-as-git](../slice-plans/086-gitignore-as-git/PLAN.md)

**Evidence (2026-12-28):** matchers against `git check-ignore` 2.50.1 on 317 GitHub
templates and 900 combinations of common rules, 35,139 paths.

| Matcher | Templates that differ | Combinations that differ |
|---|---|---|
| Today, `PathSpec` 0.12.1 and 1.1.1 | 7 and 6 | 170 and 170 |
| `GitIgnoreSpec` 0.12.1 and 1.1.1 | 3 and 2 | 118 and 127 |
| A throwaway standard-library matcher of 54 lines | 0 | 0 |

The throwaway matcher misses `build**/generated.py` with
`build-debug/lib/generated.py`. The update covers it.
