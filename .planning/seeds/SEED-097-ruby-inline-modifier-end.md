---
id: SEED-097
status: active
scope: one story
---

# SEED-097 — Ruby modifier conditions before an inline `end`

<a id="ruby-inline-modifier-before-end"></a>

### Report Ruby methods that have a modifier `if` before an `end` on the same line

**Identity:** SEED-097#ruby-inline-modifier-before-end
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/081-ruby-inline-modifier-end/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"3680ddc7f5d48b3a980504d1752d1dda36d1f5be1f54121b4d39d9a0a5b57ae7","plan":"2f2b5de351660ecdda16f50380bb3d77a3b86d637b5d88a7502eca3b050c3998"}}
```

**Goal** — Ruby users see every method, with its own line range and CCN, when
a modifier `if` or `unless` comes right before an `end` on the same line.
Today Lizard misses that `end`. A top-level method disappears from the
results. A method in a class runs on to the end of the class.

**Source** — Found while delivering SEED-091#pr-781-ruby-nesting-depth. Master
had the bug before that change, with or without `-END`. Confirmed on master at
`6324bcab` on December 22, 2026.

**Scope** — An `end` that the modifier condition did not open closes the
surrounding block or method, as a `}` already does. An `end` that closes a
`do` or `begin` inside the condition must keep working as it does today. A
modifier `while`, a `;` before the `end`, and brace blocks already give the
right result. Lua shares the modifier state, so its results must not change.

**Key examples**

- Report `sweep` at lines 1-3 with CCN 2, and any method after it as before.
  Today `sweep` is missing. `unless` in place of `if` must give the same result.

  ```ruby
  def sweep(jobs)
    jobs.each do |job| job.run if job.ready? end
  end
  ```

- Put the same `sweep` in a class, followed by a method `after`. Report
  `sweep` over its own three lines. Today it ends at the `end` of the class.
- Report the one-line method `def ready(a) return a if a.ok? end` with CCN 2.
  Today it is missing.
- Keep reporting a three-line `sweep` with CCN 2 when its body is
  `stop if jobs.any? do |job| job.late? end`.
