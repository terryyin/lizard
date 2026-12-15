---
id: SEED-090
status: active
planted: 2026-12-15
scope: two stories
---

# SEED-090 — Cognitive brace counter follow-ups

Both stories came from the SEED-088 execution retrospective, after the
C-family ternary comma work landed. The developer asked for both to be
queued.

<a id="lambda-argument-statement-depth"></a>

### Finish lambda statements at their bracket depth in Java and C#

**Identity:** SEED-090#lambda-argument-statement-depth
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Java and C# users a cognitive complexity score that nests
each `if` in a lambda body by its real structure when the lambda is a
call argument.

**Scope:** Inside a bracketed lambda body, a statement ends its braceless
`if` body at the lambda's own bracket depth. SEED-088 made this rule hold
for C, C++ and Objective-C behind the `track_ternary_arms` profile flag.
Java, C# and the other brace languages still let one braceless `if` nest
the next. Preserve function boundaries, CCN and existing scores
elsewhere.

**Key examples**

- In Java, `return pick(() -> { if (low) return 1; if (high) return 2; return 0; });`
  scores 4, as the C++ subscript lambda now does. Trunk `fa0bfe04` and the
  SEED-088 candidate both score it 5.
- The same expression with `=>` in C# scores 4.

<a id="c-family-brace-counter"></a>

### Gather C-family ternary arm rules behind one brace counter variant

**Identity:** SEED-090#c-family-brace-counter
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Let Lizard maintainers change the brace counter's statement and
ternary rules in one place for each language family.

**Scope:** `profile.track_ternary_arms` is checked at about 17 sites in
`cognitive_brace.py`, `cognitive_actions.py`, `cognitive_expression.py`,
`cognitive_heads.py` and `cognitive_operator.py`. Give the C-family rules
one home, for example a brace counter variant with overridden hooks.
Every score, name, boundary and the per-token cost measured in SEED-088
stays unchanged. Settle the lambda story above first when both are taken,
because it may remove some of these checks.

**Key examples**

- After the change, the existing cognitive test modules pass unchanged,
  and the C-family checks no longer repeat the profile flag test at each
  site.
