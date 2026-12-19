---
id: SEED-094
status: active
scope: parser corrections from the December 18 review
---

# SEED-094 — Parser corrections from the December 18 review

<a id="qualify-parser-prs"></a>

### Qualify the remaining parser fixes on a quiet host

**Identity:** SEED-094#qualify-parser-prs
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/068-qualify-parser-prs/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"20a6d8070aa810d29beffa6d33d04d4ad8a2433127778db2863f6d849afc5355","plan":"7479503f5d876747d8ebfcff34851e06ccd07a41f54c375985bb01e8308025da"}}
```

**Source:** [PR #696](https://github.com/terryyin/lizard/pull/696) and
[PR #831](https://github.com/terryyin/lizard/pull/831). Both heads changed
after the December 18 review, which measured `90e851ae` and `34bb5290`.

**Goal** — Lizard users get the corrected metrics without slowing ordinary
analysis. Each contributor gets a decision made against the master their
change would enter.

**Scope**

- Decide each PR separately on its current head: merge it, or leave it open
  with a reproducible reason and a linked correction.
- Check behavior against current master, then measure the affected APIs and
  the mixed CLI with the paired runner. Resolve regressions before merging.
- Refresh the exact head, simulated merge and hosted checks for each PR.
- Keep one solution for the Kotlin `else if` defect.
  [PR #808](https://github.com/terryyin/lizard/pull/808) fixes the same thing
  and #831 replaces it.
- Other Kotlin, cognitive and nesting depth work stays with its own stories,
  including #770 and #822.
- **Needed to run:** the timing needs a quiet host on AC power with no other
  benchmark, build or browser suite running, for about an hour per PR.

**Key examples**

- With `-Ecognitive`, `return useBase ? super.supports() : false;` in a JS or
  TS method counts 1. Master reports 0. The function after it is unaffected.
- In Java, `List<? super Integer>` and `List<@A(1) ? super String>` add
  nothing, as on master.
- With `-END`, this Kotlin function has depth 2. Master reports 1. An empty
  function after it stays at 0, also when the file contains `#` lines.

  ```kotlin
  fun sample(offline: Boolean, cached: Boolean, stale: Boolean): Int {
      if (offline) { return 1 }
      else if (cached) { if (stale) return 2 }
      return 0
  }
  ```

- A Kotlin `if` that follows a finished `else if` chain starts at its own
  depth, so `else if (cached) return 2` and then `if (stale) { return 3 }`
  gives 1.
- Ordinary Kotlin files produce the same tokens as on master, with and
  without `#` directives.
