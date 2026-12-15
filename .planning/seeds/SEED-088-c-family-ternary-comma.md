---
id: SEED-088
status: active
planted: 2026-12-12
scope: one story
---

# SEED-088 — C-family ternary boundaries

<a id="c-family-ternary-comma"></a>

### Count C-family ternary arms across commas

**Identity:** SEED-088#c-family-ternary-comma
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/057-c-family-ternary-comma/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"f69073619e8842c61112adc0f237c439caed6b4ca41b95f9426be986ca48e2db","plan":"87c3f5abee62e89821c434808534a6598965158a4befc80123e5a1a8ab73d6ab"}}
```

**Goal:** Give C and C++ users a cognitive complexity score that reflects
which conditionals are nested, even when a comma appears before the next
`?` or the source is a shared header.

**Scope:** Follow up on [PR #734](https://github.com/terryyin/lizard/pull/734).
A comma in a true arm leaves that arm open until its matching colon. A
separator ends completed conditionals at its own depth. Distinguish the
comma in a C++ operator name from a separator after a C identifier in
`.h` files. Preserve argument boundaries, public parameter names, CCN and
the identity and range of each function. The correction covers ternary
and delimiter recognition. General changes to statement labels, attributes
and array parameter extraction are outside this story.

**Key examples**

- In C or C++, `allowed ? record_access(), cached ? saved : fresh : 0`
  scores 3. The outer conditional contributes 1 and the nested one adds 2.
  In `go(a ? 1 : 2, b ? 3 : 4)` the two arguments are peers and score 2.
- In a C++ source or shared header with an overloaded comma operator,
  `ready ? 1 : compare == &operator, ? 2 : 3` scores 3 in either comparison
  order. With C integer parameters in a source or shared header,
  `(ready ? 1 : operator, cached ? 2 : 3)` scores 2.
- Under default analysis, `int choose(int array<:2:>, int count)` still
  reports the names `array` and `count`. The array bound is part of the
  declaration and must never replace the first name.

**Plan:** [Count C-family ternary arms across commas](../slice-plans/057-c-family-ternary-comma/PLAN.md)
