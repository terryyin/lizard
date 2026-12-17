---
id: SEED-090
status: active
planted: 2026-12-15
scope: one remaining story
---

# SEED-090 — Cognitive brace counter follow-ups

This follow-up came from the SEED-088 execution retrospective after the
C-family ternary comma work landed.

<a id="c-family-brace-counter"></a>

### Gather C-family ternary arm rules behind one brace counter variant

**Identity:** SEED-090#c-family-brace-counter
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/059-c-family-brace-counter/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"355e20bb93a2d02432ee43c79691fb2c7f9c60b8ec5837ece6584b42425af275","plan":"2d6c9bf38d528f491fcc4b0599a6f6846a4897beee66bb3e38b9801a519b79ab"}}
```

**Goal:** Let Lizard maintainers change the brace counter's statement and
ternary rules in one place for each language family.

**Scope:** `profile.track_ternary_arms` is checked at 12 sites in
`cognitive_brace.py`, `cognitive_actions.py`, `cognitive_expression.py`,
`cognitive_heads.py` and `cognitive_operator.py`. Give the rules of C, C++
and Objective-C one home, and choose it once per file instead of testing a
flag at each site. Every score, name and boundary stays unchanged, and
cognitive analysis gets no slower.

The five statement-depth checks now apply to every brace language. Keep
them in the shared counter.

Not included: new scoring rules, and the checks for other language
families, such as `paren_heads` or `tagged_colons`.

**Key examples**

- A maintainer who looks for how a C comma treats a ternary arm finds that
  rule with the other C-family rules. No shared module tests for the C
  family.
- The existing cognitive tests pass unchanged.
- In C++, `return low ? Pair{0, 0} : Pair{1, high ? 2 : 3};` still scores 3.
  No existing test notices when this rule is lost, so it gains one.
- Java, JavaScript, Go and the other brace languages keep their scores.
