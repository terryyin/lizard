# Report Ruby methods that have a modifier `if` before an `end` on the same line

**Identity:** SEED-097#ruby-inline-modifier-before-end

**Source:** [Story and examples](../../seeds/SEED-097-ruby-inline-modifier-end.md#ruby-inline-modifier-before-end)

## Goal and scope

Ruby users see every method, with its own line range and CCN, when a
modifier `if` or `unless` comes right before an `end` on the same line. An
`end` that the modifier's condition did not open closes the surrounding
block or method, as a `}` already does. An `end` that closes a `do` or
`begin` inside the condition keeps working. Lua results do not change.

Out: the nesting depth that `-END` reports for a `rescue` modifier, and any
other modifier behavior. A modifier `while`, a `;` before the `end`, and
brace blocks already give the right result and only stay as they are.

## Current decisions

- The existing owner is `RubylikeStateMachine._if` in
  `lizard_languages/rubylike.py`. It already hands a `}` that the condition
  did not open to `_state_global`, and counts braces in `br_count`. Extend
  that one rule to `end`. Add no second state or counter.
- In the condition, `do`, `begin` and the function keyword open with the
  braces, and `end` closes with `}`. An `end` or `}` at count zero ends the
  modifier and goes to `_state_global`. The function keyword is counted so
  that a Lua `function ... end` inside a condition before `then` stays
  inside it, as today.
- A token the reader marks as a method name, such as `m.end(0)` or `x.do`,
  opens and closes nothing in the condition.
- `rubylike.py` has 173 lines and the change adds about 5. Put the Ruby
  tests in `test/test_languages/testRubyModifierEnds.py` and the Lua test in
  `test/test_languages/testLuaModifierEnds.py`. The first keeps
  `testRubyBlockEnds.py` under the 250-line limit, and takes its one-line
  block modifier test. The second leaves the oversized `testLua.py` alone.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).
  No North Star topic exists for this work.

## Decisive premises

Observed December 22, 2026 under Nix Python 3.9 in this checkout at
`bcc49fd5`, through `nix develop -c python lizard.py <file>.rb`, without and
with `-END`. The scratch change is the rule under Current decisions, applied
to `_if` and reverted.

| Consuming operation | Result |
| --- | --- |
| The seed's first example and its `unless` form, this checkout | `sweep` is missing. `after` is reported at 5-7. |
| The same `sweep` in a class before `after`, this checkout | `sweep` is reported at 2-9 with CCN 2, to the `end` of the class. |
| `def ready(a) return a if a.ok? end`, this checkout | `ready` is missing. |
| `stop if jobs.any? do \|job\| job.late? end` in `sweep`, this checkout | `sweep` 1-3 with CCN 2. |
| A modifier `while`, `;` before `end`, a brace block, `x = begin; 1; end if jobs.any?`, this checkout | Each method is reported over its three lines with CCN 2. |
| All of the above with the scratch change | `sweep` 1-3 CCN 2 for `if` and `unless`, 2-4 in the class with `after` at 6-8, `ready` 1-1 CCN 2. The four rows that were right keep their result. With `-END`, `sweep` and `ready` have nesting depth 1. |
| `if (job.ready?) end` and `if job.ready? && job.ok end` in place of the condition | Missing in this checkout. With the scratch change, 3 lines with CCN 2 and CCN 3. |
| `nix develop -c python -m pytest` with the scratch change | 5,137 passed, 6 skipped. No existing Ruby or Lua test reads a changed value. |
| A Lua function `a` with `f() if g(function() return 1 end) then x() end` on its second line, before a function `b` | `a` 1-3 and `b` 5-7 in this checkout and with the scratch change. With the scratch change but without counting the function keyword, `a` ends at line 2. |

## Ordered slices

### 1. Close the surrounding block at an `end` after a modifier condition

Type: Behavior

Status: done

Behavior: Given a Ruby method whose block or body has a modifier `if` or
`unless` followed by `end` on the same line, when Lizard analyzes the file,
the method is reported with its own line range and CCN, and the methods
after it are reported as before.

Proof: tests in `testRubyModifierEnds.py` through `analyze_source_code`, each
with a following method `after` that keeps its lines.

- The seed's `sweep` gives lines 1-3 and CCN 2, for `if` and for `unless`.
  Both fail before the change.
- `sweep` in a class gives its own three lines. It fails before the change.
- `def ready(a) return a if a.ok? end` gives CCN 2. It fails before the
  change.
- `stop if jobs.any? do |job| job.late? end` keeps `sweep` at 1-3 with
  CCN 2. Check that it fails when `do` is not counted.
- With the `nd` extension through `FileAnalyzer`, the seed's `sweep` has
  nesting depth 1.
- In `testLuaModifierEnds.py`, a function with `f() if g(function() return 1 end) then
  x() end` on one line before a second function keeps both functions at
  their own lines. Check that it fails when the function keyword is not
  counted.

Then the Ruby and Lua test files and the full checks below.

Result, December 22, 2026: the three Ruby promises that the plan marks as
failing, and the nesting depth, failed before the change and pass with it. The
condition tests fail when `do` or the function keyword is not counted.
`nix develop -c make` passes.

## Story obligations

### G1. A one-line `if ... then ... end` in the condition still ends the method early
Reported: slice 1 — "An `if ... then ... end` nested inside a block or function in a modifier's condition still ends the method a line early."
Story clause: "An `end` that closes a `do` or `begin` inside the condition must keep working as it does today."
Disposition: excluded "An `end` that closes a `do` or `begin` inside the condition must keep working as it does today."

### G2. A `do` block over more lines in the condition still ends the method early
Reported: slice 1 — "Found in the retrospective: the line end inside `stop if jobs.any? do |job|` ends the modifier, so the `end` of the block ends the method. The result is the same at 102e0fea."
Story clause: "An `end` that closes a `do` or `begin` inside the condition must keep working as it does today."
Disposition: excluded "An `end` that closes a `do` or `begin` inside the condition must keep working as it does today."

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testRuby*.py test/test_languages/testLua*.py
nix develop -c python -m pytest
nix develop -c make
```

[AGENTS.md](../../../AGENTS.md) requires the full suite before a change is
complete. `make` adds the style checks for the changed reader.

## Plan review

Slice-plan refinement was not needed: one behavior, one rule in one state,
with its own proof. This review found no remaining slice-specific concern.

## Execution complete

Product advice: no change to the queue. One possible later story, for the
developer to decide: a modifier condition that holds a one-line
`if ... then ... end` or a `do` block over more lines still ends the method
early (G1, G2). Both were so before this work and look rare.
