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
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/057-c-family-ternary-comma/PLAN.md","assessment":"not-ready","reasons":["Validate a shared-header comma transition on the C and C++ controls without the default analyzer parameter-name regression."],"basis":{"document":"b6526ee7ef39bd62add48e4b97c0135e684fb6f4d4093ab9293fd7fdd37a931b","plan":"fb787d8202a25cc4a0edaa58b88476518bef6e5786970f442a2f9f62d25c93dc"}}
```

**Goal:** Lizard users get the correct cognitive complexity for nested C
and C++ conditional expressions containing commas, including C++ in shared
headers.

**Scope:** Follow up on [PR #734](https://github.com/terryyin/lizard/pull/734).
Keep existing C identifier and argument separation behavior, along with
public parameter names and function boundaries. Keep the correction within
ternary and delimiter recognition.

**Plan:** [Count C-family ternary arms across commas](../slice-plans/057-c-family-ternary-comma/PLAN.md)
