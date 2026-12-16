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
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/058-lambda-statement-bracket-depth/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"c5ae88ff58927ca8d564cea7c53390f9645fcd1eba56ab643f9842e11677a9a6","plan":"fb9483957c8d3848d7a6e5b7efcc9cd68e23120465f9d654c9eee011351e9f51"}}
```

**Goal:** Give Java and C# users a cognitive complexity score that nests
each `if` in a lambda body by its real structure when the lambda is a
call argument.

**Scope:** A braceless body or a ternary ends only at a statement or block
boundary at its own bracket depth. SEED-088 made this rule hold for C, C++
and Objective-C behind the `track_ternary_arms` profile flag. Apply it to
every brace language, with no exception per language. In the same way, the
`}` of an object literal or initializer does not end a ternary that
continues after it.

The developer decided on 2026-12-16 to include JavaScript, TypeScript and
JSX. Their callbacks already score correctly, but some of their ternary
scores change, up or down, to the correct value. Preserve function
boundaries, CCN and all other scores.

Not included: newlines as statement ends inside brackets (Kotlin, Scala,
Groovy, Swift), commas between object properties inside a ternary arm,
and the other `track_ternary_arms` checks, which belong to the next story.

**Key examples**

- In Java, `return pick(() -> { if (low) return 1; if (high) return 2; return 0; });`
  scores 4 instead of 5, as in C++. With `=>` in C# it also scores 4.
- In the same lambda, `if (low) for (...) { go(x); } if (high) return 2;`
  scores 7 instead of 8.
- `if (low) if (high) return 2;` in the lambda still nests and scores 5.
- In TSX, `return (<g a={x ? 1 : 2}><h b={y ? 1 : 2} /></g>);` scores 2
  instead of 3, as it does without the outer parentheses.
- In JavaScript, `return x ? 1 : y ? { a: 1 } : z ? 2 : 3;` scores 6
  instead of 4.

<a id="c-family-brace-counter"></a>

### Gather C-family ternary arm rules behind one brace counter variant

**Identity:** SEED-090#c-family-brace-counter
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/059-c-family-brace-counter/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"355e20bb93a2d02432ee43c79691fb2c7f9c60b8ec5837ece6584b42425af275","plan":"2d6c9bf38d528f491fcc4b0599a6f6846a4897beee66bb3e38b9801a519b79ab"}}
```

**Goal:** Let Lizard maintainers change the brace counter's statement and
ternary rules in one place for each language family.

**Scope:** `profile.track_ternary_arms` is checked at 17 sites in
`cognitive_brace.py`, `cognitive_actions.py`, `cognitive_expression.py`,
`cognitive_heads.py` and `cognitive_operator.py`. Give the rules of C, C++
and Objective-C one home, and choose it once per file instead of testing a
flag at each site. Every score, name and boundary stays unchanged, and
cognitive analysis gets no slower.

The lambda story above makes five of the 17 checks general. Take it first
when both are waiting. This story does not need to wait for it.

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
