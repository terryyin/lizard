---
id: SEED-083
status: active
scope: one story
---

# SEED-083 — To the reserved process issue and the pr…

<a id="ad-hoc-work"></a>

### To the reserved process issue and the pr…

**Identity:** SEED-083#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Carry out the work requested in this session: process the open
issues and pull requests created in the last 72 hours, ignoring drafts.

**Scope (frozen 2026-12-02):**
- Open issues created since 2026-11-29: none.
- PR #854 (https://github.com/terryyin/lizard/pull/854), "Test an asserted
  TypeScript function in a braceless if" — test-only follow-up to #797/#788.
- PR #855 is a draft and is excluded.

**Outcome:** PR #854 reaches an evidenced disposition (merge, correction or
rejection) on master.

**Key example:** `if (ready)\n  resolve = function () { return true }!\n
if (debug) resolve()` in a `.ts` function reports nesting depth 1 and nested
structures 1 for the enclosing function.
