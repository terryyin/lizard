---
id: SEED-092
status: active
scope: one story
---

# SEED-092 — Use the Lizard process PR and process is…

<a id="ad-hoc-work"></a>

### Use the Lizard process PR and process is…

**Identity:** SEED-092#ad-hoc-work
```json dough-story-state
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** Give Lizard users and contributors an evidenced decision on each
open issue and non-draft PR created or updated in the seven days ending
2026-12-17 22:47:29 UTC. Compare analyzer behavior and controls, check
dependencies, hosted checks and performance where affected, and link any
remaining corrections to their owners. Reuse SEED-091 for outstanding work.

**Issues** — [#856](https://github.com/terryyin/lizard/issues/856) should
serve the website and [#863](https://github.com/terryyin/lizard/issues/863)
should give equivalent Fortran spellings equal complexity and preserve both
procedures in all eight examples.

**Pull requests** — frozen against master `6a2d7fc4`.

- [#665](https://github.com/terryyin/lizard/pull/665) at `46b9f63de1fa` — Fix PHP method names after trait adaptations
- [#667](https://github.com/terryyin/lizard/pull/667) at `ea21f6283661` — Keep nested strings inside C# interpolation expressions
- [#671](https://github.com/terryyin/lizard/pull/671) at `73fd5b559527` — Keep C and C++ functions after global left shifts
- [#696](https://github.com/terryyin/lizard/pull/696) at `90e851ae34ff` — Count JS and TS ternaries that start a branch with super
- [#703](https://github.com/terryyin/lizard/pull/703) at `418dcbee6669` — Fix Rust function bodies after braced return types
- [#710](https://github.com/terryyin/lizard/pull/710) at `39bfffb5f4fb` — Count each PHP function parameter separately
- [#721](https://github.com/terryyin/lizard/pull/721) at `8bedf200a413` — Keep logical AND counts before nested assignments in C and C++
- [#728](https://github.com/terryyin/lizard/pull/728) at `65a629d5e809` — Skip PHP method declarations without bodies
- [#741](https://github.com/terryyin/lizard/pull/741) at `fde9aff88275` — Skip TypeScript overload signatures without a body
- [#743](https://github.com/terryyin/lizard/pull/743) at `d04105fdcdcc` — Distinguish JavaScript nested declarations from recursive calls
- [#745](https://github.com/terryyin/lizard/pull/745) at `12872e2d5760` — Count conditions in JavaScript and TypeScript template interpolations
- [#752](https://github.com/terryyin/lizard/pull/752) at `5e00fd4869a9` — Count PHP short-circuit word operators
- [#770](https://github.com/terryyin/lizard/pull/770) at `f0d65df4f49a` — End Kotlin expression bodies at the next statement
- [#781](https://github.com/terryyin/lizard/pull/781) at `12c81fa49100` — End Ruby nesting depth at statement and block boundaries
- [#800](https://github.com/terryyin/lizard/pull/800) at `9aaffa7a97f0` — Fix cognitive complexity around TypeScript call type arguments
- [#811](https://github.com/terryyin/lizard/pull/811) at `f32354f9a9b1` — Keep class field callbacks after a line break before an operator
- [#818](https://github.com/terryyin/lizard/pull/818) at `7773eebf2ac2` — Read awaited object methods in generic async arrows
- [#820](https://github.com/terryyin/lizard/pull/820) at `8ba1042a5ffc` — Keep Go if initializers inside the enclosing nesting level
- [#822](https://github.com/terryyin/lizard/pull/822) at `07cfa2447d2b` — Preserve nesting around condition blocks and lambda bodies
- [#823](https://github.com/terryyin/lizard/pull/823) at `10e118984dbb` — Preserve complete Scala names inside backticks
- [#826](https://github.com/terryyin/lizard/pull/826) at `0ae4221f5a5b` — Read the full Scala method signature before the body
- [#831](https://github.com/terryyin/lizard/pull/831) at `34bb529022aa` — Keep Kotlin nesting depth consistent across else branches
- [#838](https://github.com/terryyin/lizard/pull/838) at `215d4283fb3b` — Keep escaped TypeScript names inside type annotations
- [#841](https://github.com/terryyin/lizard/pull/841) at `3d1e8341bd9f` — Keep TypeScript generic arrow constraints out of the function list
- [#858](https://github.com/terryyin/lizard/pull/858) at `5ef71dfe5376` — Read Rust ranges, float literals and `*=`, `/=`, `%=` as one token each
- [#861](https://github.com/terryyin/lizard/pull/861) at `f0d14aac674a` — Count Rust `match` and `loop` as nested structures (-ENS)
- [#862](https://github.com/terryyin/lizard/pull/862) at `a188909c41f3` — build(deps-dev): bump vite from 8.3.5 to 8.4.4 in /website/frontend
