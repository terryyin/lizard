# Forgive directives do not leak past bodyless declarations

**Identity:** SEED-082#forgive-bodyless-declarations

**Source:** [Forgive directives do not leak past bodyless declarations (PR #769)](../../seeds/SEED-082-deferred-pr-corrections.md#forgive-bodyless-declarations)

## Goal and scope

A user who writes `// #lizard forgives` before a bodyless declaration
(abstract or interface method, pure virtual, C prototype, protocol
requirement) sees the next real function still reported, in C, C++, Java, C#,
TypeScript, Scala, Swift and Kotlin. One core rule spends the pending
directive at a bodyless declaration; each reader only reports that point.

Excluded, per the seed: Rust (already correct, unchanged); positional
tracking of which declaration a directive precedes; `#lizard forgives(metrics)`,
`#lizard forgive global` and same-line trailing directives. A directive before
any construct a reader abandons as bodyless is spent, so
`// #lizard forgives`, `Foo x(a);`, `int f(){…}` reports `f`.

Key examples are the seed's table and its unchanged and boundary cases, read
as the names in `analyze_file.analyze_source_code(<file name>, code).function_list`.

## Current decisions

- **Start condition.** PR #769 moved to `313a095e` after the revision
  request. Before Take, that head (or any later one) goes through
  `lizard-process-pr` review. This plan applies only if that review still
  rejects the mechanism. Evidence for that review: the head adds ~500 lines of
  product code (positional `next_token`/`scope_start`/`inline_next`
  bookkeeping, namespace start tokens, a new `CppStates` with C++ expression
  heuristics). The design below reached every key example with ~18 product
  lines and a green suite (premise 3).
- **Where the work lands.** The contributor branch
  `AbdelrahmanHafez/lizard:fix/kotlin-abstract-method-forgiveness` allows
  maintainer edits. Base the slices on trunk, and publish as a replacement
  or on that branch under `lizard-process-pr` sections 4 and 5. Keep the
  contributor's Kotlin regression tests if they still pass. Either way,
  credit the contributor.
- **One core rule.** `FileInfoBuilder` gains one method (for example
  `abandon_declaration()`) that clears the pending `forgive`. It keeps no
  directive positions or owners. Readers call it only where they know a
  declaration has no body:
  - C-like readers (`clike_states.py` `_state_dec_to_imp`): the non-name,
    non-`{` token after a parameter list, such as `;` or `=` in `= 0`. Use
    `self.next(self._state_global, token)` so the file stays at 250 lines.
  - Kotlin (`kotlin_states.py`): the existing `_ends_declaration` fold.
  - TypeScript (`typescript_declarations.py`): the `abstract` member
    modifier, since an abstract member never has a body.
  - Swift: the end of a skipped `protocol` body.
  - Scala: a `def` without `=` that meets the next `def` or a closing `}`.
- **No generic fold hook.** `CodeStateMachine.fold_into_enclosing_function`
  must not spend the directive. Swift computed properties fold too, and a
  directive before `var x: Int { get {…} }` must keep forgiving its accessor.
  This also leaves `code_reader.py` (269 lines) untouched.
- **Rust unchanged.** Its local `_forgive_enclosing` tells a directive before
  a nested `extern` block from one directly before a bodyless `fn`. A core
  nesting-level version failed there because golike readers open blocks
  through state-machine clones the core cannot see (premise 4). `rust.py` is
  at 255 lines and needs no edit.
- **Oversized file.** `swift.py` (404 lines) gets one edit. Slice 2 first
  moves `SwiftStates` and `_PropertyHeader` (lines 185–404) into a new
  `lizard_languages/swift_states.py`. This follows the `kotlin_states.py` and
  `typescript_states.py` precedent. `swift.py` keeps the reader, label
  preprocessing and tokenizer helpers. Callers import only `SwiftReader`
  (`__init__.py`) and `SwiftReplaceLabel` (`kotlin.py`), so both stay
  stable. Swift tests prove the move preserves behavior. Both files end at
  most 250 lines.
- **Tests.** Add one `pytest.mark.parametrize` table for the bodyless examples
  in `test/testCommentOptions.py` (38 lines, the forgiveness test home),
  through `analyze_file.analyze_source_code`. Slices add rows to it. Keep the
  file at most 250 lines.
- **Local gate.** [AGENTS.md](../../../AGENTS.md) requires
  `nix develop -c python -m pytest` and `nix develop -c make` before
  completion. `lizard-process-pr` section 4 requires the same before it
  accepts the candidate. Focused runs: `test/testCommentOptions.py` plus the
  touched reader's `test/test_languages/test<Lang>*.py`.
- **Performance.** The rule runs once per bodyless declaration and adds no
  per-token work. Qualification records that explanation. It benchmarks
  only if the final diff adds per-token work.
- No Accepted ADR changes. ADR 0001's **Forgive** term is unchanged.

## Decisive premises

Observed on 2026-12-01 in the preparation workspace at `fb721e1d`, whose
`lizard_core`, `lizard_languages` and `test` trees match trunk `65ce20fb`.
The command was `nix develop -c python` with
`analyze_file.analyze_source_code`. Scratch edits were reverted.

| # | Premise and operation | Observation and result |
| --- | --- | --- |
| 1 | The leak reproduces in every covered reader. | The seed's shapes hide `f` in Java, C++, C (`.h`), C#, TS, Scala, Swift and Kotlin. Java `interface` + later class also hides it. Rust reports `f`. A directive before a function forgives only that function. |
| 2 | Scala's bodyless `def` absorbs the next `def`. | Without a directive, `def read(): Int` followed by `def f(): Int = { if(a) 1 else 2 }` reports `('read', line 2, CCN 2)`, not `f`. |
| 3 | The planned hooks satisfy every example and break no test. | Scratch with a core `abandon_declaration()` (`forgive = False`) and the five hook points in Current decisions, Rust untouched: all eight seed rows report `f`/`F`. `@Override` keeps forgiving its method. `Foo x(a);` then `f` reports `f`. A C++ local prototype inside a forgiven body keeps the body forgiven. Scala reports `('f', 3, 2)`. `python -m pytest -q`: 4204 passed, 6 skipped. `clike_states.py` stays at 250 lines. |
| 4 | A generic fold hook or a core in-body rule is unsafe. | Hooking `fold_into_enclosing_function` failed `testRust::test_forgive_in_foreign_block_stays_with_the_declaration`. Recording `current_nesting_level` at the directive also failed it: `parent_pid` was reported. Nothing else failed. |
| 5 | TypeScript abstract members open no provisional function. | `_push_function_to_stack` returns early in `_in_abstract_context`. A hook at the abstract `;` in `javascript_functions.py` left `f` hidden. The `abstract` modifier hook in premise 3 works. |

## Ordered slices

### 1. Bodyless C-family, Kotlin and TypeScript declarations spend the directive

Type: Behavior

Status: done

Proof: a parametrized test in `test/testCommentOptions.py` with the seed rows
for Java, C++, C, C#, TypeScript and Kotlin. It also covers the unchanged
examples: a directive before a function forgives only that function; an
`@Override` method stays forgiven; and the `Foo x(a);` boundary reports `f`.
Every new row is red on trunk. Scratch-removing the core rule turns them red
again. `testRust.py` stays green unchanged. Run `test/testCommentOptions.py`,
`test/test_languages/testCAndCPP.py`, `testCpp*.py`, `testJava*.py`, `testCsharp*.py`,
`testTypeScript*.py` and `testKotlin*.py`.

Behavior: `// #lizard forgives` precedes a bodyless declaration in one of these
readers → the file is analyzed → the next real function is reported, and a
directive directly before a function still forgives only it.

Accepted proof: `test_directive_before_bodyless_declaration_is_spent`
(`BODYLESS_DIRECTIVES`, 7 rows) was 7 red on trunk and red again with the
core rule scratch-removed; `test_directive_before_a_function_forgives_only_it`
(`FUNCTION_DIRECTIVES`, 2 guard rows) green throughout. Focused suites
including `testRust.py`: 1710 passed. Full suite: 4213 passed, 6 skipped.
Learning: Java, C++ and C# report class members as `A::f`/`A::F`; later rows
must expect the reader's qualified name. Refactor follow-up candidate (out of
scope here): `rust.py` sets `context.forgive = False` directly and could call
`abandon_declaration()`.

### 2. Swift states live in their own module

Type: Structure

Status: done

Proof: `test/test_languages/testSwift*.py` and `test/test_languages/testKotlin*.py`
(Kotlin uses `SwiftReplaceLabel`) stay green with no test edits. `swift.py`
and `swift_states.py` are each at most 250 lines.

Internal change: move `SwiftStates` and `_PropertyHeader` into
`lizard_languages/swift_states.py`, with no change to tokens or results.
Enables slice 3.

Accepted proof: line-preserving move (sorted-line diff differs only in
imports and a module docstring); `swift.py` 177 lines, `swift_states.py` 232.
Swift and Kotlin tests: 198 passed; full suite 4213 passed, 6 skipped; no test
edits. Refactor renamed the shared helper `_is_local_name` to `is_identifier`
in `swift_states.py` (imported by `swift.py`, avoiding a cycle).

### 3. Swift protocol requirements spend the directive

Type: Behavior

Status: done

Proof: the Swift row (a directive in `protocol P { func read() -> Int }`, then
`func f()`) is red after slice 2 and green after this slice. It reports `f`.
Run `test/testCommentOptions.py` and `test/test_languages/testSwift*.py`.

Behavior: `// #lizard forgives` inside a protocol body → the file is analyzed
→ the function after the protocol is reported.

Accepted proof: `BODYLESS_DIRECTIVES[Swift]` red before the `_protocol`
hook, green after. Guard row `FUNCTION_DIRECTIVES[Swift computed property
accessor]` green before and after (premise 4 holds). Focused CommentOptions,
Swift and Kotlin: 194 passed; full suite 4215 passed, 6 skipped. The directive
is spent at the protocol's closing `}`, wherever it sits inside the body.

### 4. A bodyless Scala `def` ends at the next definition and spends the directive

Type: Behavior

Status: done

Proof: the Scala row reports `f`. A second assertion without the directive
reports `f` (line 3, CCN 2) instead of `read`. Both are red on trunk. A
bodyless `def` before the class's closing `}`, then a top-level function,
reports that function. Run `test/testCommentOptions.py` and
`test/test_languages/testScala*.py`.

Behavior: a Scala `def` with no `=` is followed by another `def` or the closing
`}` → the file is analyzed → the bodyless `def` owns no body, the next
function is reported under its own name, and a directive before the bodyless
`def` forgives nothing else.

Accepted proof: `BODYLESS_DIRECTIVES[Scala]`, `[Scala bodyless def before
closing brace]` and `testScala.py::test_bodyless_def_owns_no_body`
(`('f', 3, 2)`) red before, green after. Full suite 4218 passed, 6 skipped.
Refactor: Scala and Kotlin share `GoLikeStates._abandon_bodyless_declaration`
(fold, spend the directive, un-count the first line and token, re-dispatch).
Learning (follow-up, outside this slice's promise): a parameterless bodyless
Scala member, `def size: Int`, goes through the parameterless-`def` path,
which cannot tell it from `def size: Int = 1` at `:`, so a directive before
it still hides the next function. A further refactor candidate: the
fold-and-un-count step without spending also appears in Scala's parameterless
path, Swift `_computed_property_body` and Rust `_fold_signature`.

### 5. A directive is spent only when it was waiting for the bodyless declaration

Type: Behavior

Status: done

Source: wrap-up regression check on `fdb9aefe` against base `4d49f0aa`, and the
PR #769 contributor's `testKotlinForgiveness.py`. The developer chose to repair on
this branch and keep the small design (2026-12-01).

Regressions to undo (each was forgiven on base and is reported on `fdb9aefe`):
- A directive placed after a bodyless declaration and before a function is
  spent when the next `fun`/`def` ends the bodyless one (Kotlin, Scala).
- A forgiven function whose body declares a local bodyless declaration loses
  its forgiveness (Kotlin, Java, TypeScript; C++ already keeps it).
- Kotlin `private set /* #lizard forgives */ get() = field` reports `get`,
  breaking the story's same-line promise.

Rule: `abandon_declaration()` spends the directive only if it was already
waiting when the bodyless declaration began, and no enclosing real function
owns it. This is the rule Rust's local `_forgive_enclosing` applies. Rust
stays unchanged.

Proof: add each regression as a row in `FUNCTION_DIRECTIVES` (the directive
still forgives its function). Every row is red on `fdb9aefe` and green after.
All slice 1–4 rows stay green. The contributor's
`test_forgiven_abstract_method_does_not_forgive_the_next_function`,
`test_forgiveness_after_an_abstract_method_applies_to_the_next_method`,
`test_abstract_method_preserves_enclosing_function_forgiveness` and
`test_directive_between_accessors_forgives_the_following_getter` should pass.
`test_forgiveness_on_a_local_abstract_method_keeps_the_outer_warning` needs
positional ownership, which this story excludes, so it is not adopted.

Accepted proof: the core `abandon_declaration(begun=True)` spends only a
directive that was waiting when the declaration began (`_forgive_waiting`,
recorded in `try_new_function`) and that no enclosing real function owns.
TypeScript calls it at `abstract` with `begun=False`; golike abandons before
folding. Red before: 9 failed (`s5-red`). After the refactor: the 4 adopted
contributor tests in `testKotlinForgiveness.py` pass, plus 4 new
`FUNCTION_DIRECTIVES` rows (2 Kotlin rows dropped as duplicates of the
contributor's). Full suite 4226 passed, 6 skipped; `make` exit 0 (pylint
9.07). The regression probe matches base. A directive between two consecutive
bodyless members is spent at the second (TS, Java, Kotlin, Scala probe).

## Execution complete

Product advice: the story's key examples are delivered in all eight readers.
Wrap-up found that slices 1–4 had regressed three cases that worked on base
(a directive after a bodyless declaration, a forgiven function enclosing a
local bodyless declaration, Kotlin same-line accessor directive). The
developer chose to repair here, so slice 5 restores them. A retrospective
probe also found pre-existing leaks the key examples did not cover
(C++ trailing `override`/`final`, TypeScript interface/object-type method
signatures and `declare function`, Scala parameterless `def size: Int`).
Correction [SEED-082#forgive-remaining-bodyless-shapes](../../seeds/SEED-082-deferred-pr-corrections.md#forgive-remaining-bodyless-shapes)
with [plan 055](../055-forgive-remaining-bodyless-shapes/PLAN.md) closes them
through the existing `abandon_declaration()`. Its slice 3 needs a maintainer
choice first: after the fix, a directive before a Scala `def handler = { def
inner() = … }` no longer hides `inner`. That follows this story's boundary
rule. PR #769 still needs its disposition: either replace it with this branch
or publish onto the contributor branch, crediting the contributor. Follow-up
refactor candidate: the fold-and-un-count step still repeats in Scala's
parameterless path, Swift `_computed_property_body` and Rust `_fold_signature`.

## Concern evidence

Refinement was not needed. There are four slices, each one outcome with its
own red/green loop. Slice 2 is the size-check prerequisite of slice 3 only.
Premise 3 observed the whole design green. This review found no remaining
slice-specific concern. The start condition is a pre-Take decision, not a
plan concern.
