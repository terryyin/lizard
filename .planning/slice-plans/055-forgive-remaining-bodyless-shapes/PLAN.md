# Forgive directives do not leak past the remaining bodyless shapes

**Identity:** SEED-082#forgive-remaining-bodyless-shapes

**Source:** [Forgive directives do not leak past the remaining bodyless shapes](../../seeds/SEED-082-deferred-pr-corrections.md#forgive-remaining-bodyless-shapes),
a retrospective correction of
SEED-082#forgive-bodyless-declarations (story at
`6097e831fa79825e76cc4c9902c54a4c417c601e:.planning/seeds/SEED-082-deferred-pr-corrections.md`).
Provenance: plan 054 at
`6097e831fa79825e76cc4c9902c54a4c417c601e:.planning/slice-plans/054-forgive-bodyless-declarations/PLAN.md`,
slices 1–4 in `e309575b`, `8047c8be`, `a47a6d0b` and `72455e6a` on base
`4d49f0aa`. Slice 5 (`403cffef`) later made `abandon_declaration()` spend
only a directive that was waiting when the declaration began and that no
enclosing real function owns (`begun=False` before the declaration starts);
recheck this plan's premises against that rule before execution.

## Goal and scope

A user who writes `// #lizard forgives` before one of the bodyless shapes
below sees the next real function still reported. This is the original
story's promise applied to shapes plan 054 did not reach. The C-like,
TypeScript and Scala readers report each bodyless point through the existing
`FileInfoBuilder.abandon_declaration()`.

Excluded:

- C++ `override final` together (two words after the parameter list). Without
  a keyword list it reads like a K&R parameter declaration such as `int a;`.
- The original story's exclusions: Rust, positional tracking,
  `#lizard forgives(metrics)`, `#lizard forgive global` and same-line
  directives.

Key examples are read as names in
`analyze_file.analyze_source_code(<file name>, code).function_list`.
`F` is `{ if(a) return 1; return 2; }` or the language's equivalent.

## Current findings

Observed at `72455e6a` and at base `4d49f0aa`. Every leak below is
pre-existing, not a regression from plan 054.

| Shape | `72455e6a` | `4d49f0aa` |
| --- | --- | --- |
| C++ `class A {` directive `int read() override;` `int f()F };` | `[]` | `[]` |
| C++ the same with `virtual int read() final;`, `int read() const override;` or `virtual int read() override = 0;` | `[]` | `[]` |
| C++ the same with `int read() override final;` (excluded) | `[]` | `[]` |
| TS `interface A {` directive `read(): number;` `}` `function f()F` | `[]` | `[]` |
| TS the same with `read: () => number;`, or `type A = {` … `}` | `[]` | `[]` |
| TS directive `declare function read(): number;` `function f()F` | `[]` | `[]` |
| Scala `trait A {` directive `def size: Int` `def f(): Int = {…}` `}` | `[]` | `[]` |
| Scala directive `def size: Int` before `}`, then a top-level `f` | `[]` | `[]` |
| Scala directive `def size: Int = 1`, then `def f()` | `[]` | `[]` |

These shapes are already correct and stay unchanged: C++ `const`,
`noexcept`, `throw()`, `-> int`, `= delete`, `= 0`; C
`int read(void) __attribute__((x));`; TS `function read(): number;`
overloads, including exported ones and those inside a class or `declare class`;
Java interface method with `throws`; C# interface method; Kotlin interface
`fun`.

**The coordinator's TypeScript finding was reversed.** A plain overload
`function read(): number;` already reports `f`, and `declare function` leaks.

## Causes

- **C++.** `_state_dec_to_imp` sends an alphabetic word after `)` to
  `_state_old_c_params`, which treats it as a K&R parameter declaration. There
  `;` returns to `_state_dec_to_imp` without spending. `= 0` is collected
  until `;` the same way.
- **TypeScript.** `typescript_declarations.py` has three skip states:
  `skip_declared_function` (`declare function`), `skip_interface` and the type
  alias's phase 4 (`type A = {…}`). They consume the signatures without
  calling `abandon_declaration()`.
- **Scala.** `ScalaStates._expect_function_dec` folds a parameterless `def`
  into the enclosing function, whether or not it has a body, and leaves the
  directive pending. No lookahead is needed. The fold point is the reader's
  "provisional function abandoned" point. The seed's boundary assumption
  already says that point spends the directive.

## Preserved promises

- Every `BODYLESS_DIRECTIVES` and `FUNCTION_DIRECTIVES` row in
  `test/testCommentOptions.py` stays green unchanged, including
  `Swift computed property accessor`, `@Override method` and
  `abandoned non-function`.
- **Swift accessor guard.** Do not hook
  `CodeStateMachine.fold_into_enclosing_function`. Scala's hook is at its own
  fold call site in `scala.py`.
- **Rust unchanged.** `rust.py` gets no edit. `testRust.py` stays green.
- **No new core rule.** `file_info_builder.py` and `code_reader.py` (269
  lines) are not edited.
- K&R C parameter declarations (`int f(a, b) int a; int b; {…}`) and
  `int f() override {…}` keep their names and CCN.

## Current decisions

- **C-like hook.** In `clike_states.py` `_state_old_c_params`, treat one word
  followed by `;`, `=` or `{` as a trailing specifier, not a K&R parameter
  declaration. That is, saved tokens of length 2: replay the token into
  `_state_dec_to_imp`. Its non-name branch spends the directive (`;`, `=`).
  `{` keeps opening the body. This generalizes the existing length-2 `{`
  branch and merges the `{`/`(` replay. The file goes from 250 to 245 lines
  (premise 3). It also covers a single macro word such as
  `int read() MACRO;`.
- **TypeScript hooks.** In `typescript_declarations.py` (245 lines, ends at
  248), call `self.context.abandon_declaration()` at three points:
  - entering `skip_declared_function`;
  - `skip_interface` closing its outer `}`;
  - the type alias's phase 4 closing its outer `}`.

  As with the Swift protocol in plan 054, the directive is spent at the
  closing `}`, wherever it sits inside the body.
- **Scala hook.** One `self.context.abandon_declaration()` after
  `fold_into_enclosing_function()` in `_expect_function_dec`'s parameterless
  branch (`scala.py` goes from 232 to 233 lines). This also changes one
  boundary under the seed's boundary assumption. A directive before
  `def handler = { def inner() = … }` no longer reaches `inner`. That `def`
  is the next declaration and is not a function. Today it hides `inner`
  (premise 4). The slice pins this with a boundary row.
- **File size.** Every touched file stays at most 250 lines.
  `test/testCommentOptions.py` (97 lines) gains rows only.
- **Tests.** Add rows to the existing `BODYLESS_DIRECTIVES` and
  `FUNCTION_DIRECTIVES` tables. Add no new test function. C++ class members are
  reported as `A::f`.
- **Local gate.** [AGENTS.md](../../../AGENTS.md) requires
  `nix develop -c python -m pytest` and `nix develop -c make` before
  completion. Focused runs: `test/testCommentOptions.py` plus the touched
  reader's `test/test_languages/test<Lang>*.py`.
- **Performance.** Each hook runs once per bodyless declaration or skipped
  type body. No per-token work is added.
- No Accepted ADR changes. ADR 0001's **Forgive** term is unchanged.

## Decisive premises

Observed on 2026-12-01 in this worktree at `72455e6a`, and in a temporary
detached worktree at `4d49f0aa` (since removed). The command was
`nix develop -c sh -c "PYTHONPATH=$PWD python <probe>"` with
`analyze_file.analyze_source_code`, the same entry point the test tables use.
The scratch edits were reverted with `git apply -R`.

| # | Premise and operation | Observation and result |
| --- | --- | --- |
| 1 | The listed shapes leak at `72455e6a`, and also at base. | Every Current findings row reports `[]` at both revisions. The "already correct" shapes report `A::f`/`f`/`B::f`/`B::F` at `72455e6a`, and `[]` at base (plan 054 fixed those). |
| 2 | The new rows discriminate. | The rows in slices 1 to 3 are the premise 1 shapes, red (`[]`) at `72455e6a` with no hook. With the scratch hooks below they are green. |
| 3 | The planned hooks fix every in-scope shape and break no test. | Scratch with the C-like, TypeScript and Scala hooks in Current decisions: every in-scope row reports `f`/`A::f`. `override final` stays `[]` (excluded). `int f() override {…}` with a directive reports only `A::g()`. K&R `int f(a, b) int a; int b; {…}` reports `f( a , b)` with CCN 2. `nix develop -c python -m pytest -q`: 4218 passed, 6 skipped. Line counts: `clike_states.py` 245, `typescript_declarations.py` 248, `scala.py` 233. |
| 4 | The Scala hook changes one boundary only. | `object A {` directive `def handler = { def inner(): Int = {…} }` `}`: `[]` at base and at `72455e6a`, `[('inner', 2)]` with the scratch hook. Without a directive, `def size: Int` then `def f()` reports `f` at all three. No existing test covers the nested case. |

## Ordered slices

### 1. A C++ declaration with one trailing specifier spends the directive

Type: Behavior

Status: done

Proof: new `BODYLESS_DIRECTIVES` rows, each `class A {` directive … `int f()F };`
→ `["A::f"]`, for `int read() override;` and
`virtual int read() const override = 0;`. Both are red at `72455e6a`. Add a
`FUNCTION_DIRECTIVES` guard row: directive, `int f() override F`,
`int g()F` → `["A::g"]`. It is green before and after. Run
`test/testCommentOptions.py`, `test/test_languages/testCAndCPP.py` and
`test/test_languages/testCpp*.py`.

Behavior: `// #lizard forgives` precedes a C++ member declaration that ends in
one trailing word (`override`, `final`, a macro) then `;` or `= 0` → the file
is analyzed → the next function is reported, and a directive before
`int f() override {…}` still forgives `f`.

Accepted proof: rows `C++ trailing specifier`, `C++ pure trailing specifier`
(red at `776b10a0`, 2 failed) and `C++ trailing specifier before a body`;
focused `testCommentOptions.py`, `testCAndCPP.py`,
`testCppOperatorDeclarations.py` 180 passed; full suite 4289 passed, 6
skipped. `clike_states.py` is 245 lines. Refactor pass: no edits.

### 2. TypeScript bodyless signatures spend the directive

Type: Behavior

Status: done

Proof: new `BODYLESS_DIRECTIVES` rows → `["f"]`, all red at `72455e6a`:
`interface A {` directive `read(): number;` `}` `function f()F`; the same in
`type A = { … }`; and directive `declare function read(): number;`
`function f()F`. The existing TypeScript row and the
`abstract` hook stay green. Run `test/testCommentOptions.py` and
`test/test_languages/testTypeScript*.py`.

Behavior: `// #lizard forgives` precedes or sits inside an interface or
object type alias, or precedes a `declare function` → the file is analyzed →
the next function is reported.

Accepted proof: rows `TypeScript interface` (also `read2: () => number;`),
`TypeScript object type alias`, `TypeScript declare function` (3 red at
`14d58e02`), and guard `TypeScript local interface and type alias` → `["g"]`,
red with `begun=True`. Learning: all three hooks use
`abandon_declaration(begun=False)`; these skip states never begin a
declaration, so the enclosing function must still own the directive. Focused
716 passed, 1 skipped; full suite 4292 passed, 6 skipped.
`typescript_declarations.py` is 249 lines. Refactor pass: no edits.

### 3. A parameterless Scala `def` spends the directive

Type: Behavior

Status: done

Proof: new `BODYLESS_DIRECTIVES` rows, red at `72455e6a`:
`trait A {` directive `def size: Int` `def f(): Int = {…}` `}` → `["f"]`; the
same with `def size: Int` before `}` and a top-level `f` → `["f"]`; and the
boundary `object A {` directive `def handler = { def inner(): Int = {…} }`
`}` → `["inner"]` (premise 4). Run `test/testCommentOptions.py` and
`test/test_languages/testScala*.py`.

Behavior: `// #lizard forgives` precedes a Scala `def` without parameters,
with or without a body → the file is analyzed → the directive is spent at that
`def`, and the next function, including one nested in its body, is reported.

Accepted proof: rows `Scala parameterless bodyless def`,
`Scala parameterless def before closing brace` and the boundary
`Scala parameterless def with a nested function` → `["inner"]` (3 red at
`8e1cebfc`), and guard `Scala local parameterless def` → `["g"]`. Focused 86
passed; full suite 4297 passed, 6 skipped. `scala.py` is 233 lines.
Correction to the Scala hook decision: the call is
`abandon_declaration(begun=False)`. After the fold, `current_function` is the
enclosing function, which `begun=True` ignores; the default form reports
`['s', 'g']` for the guard row.

Refactor pass: no edits. Named follow-up, pre-existing and outside this
correction: the Scala parameterless branch drops its next token, unlike
`GoLikeStates._abandon_bodyless_declaration`, which replays it. So
`trait A {\ndef size\ndef f(): Int = {…}\n}` and `trait A { def size }`
followed by `def f()…` report `[]` with no directive. Reusing the shared
helper reports `f`; it needs its own bug correction with a Scala test.

## Execution complete

Product advice: the three leak shapes are closed with no core rule change;
keep the remaining backlog order. The retrospective planned one correction,
[SEED-082#scala-typeless-abstract-def](../056-scala-typeless-abstract-def/PLAN.md)
(ready): a typeless abstract Scala `def` hides the next function even without
a directive, pre-existing at `e78b73f9`. Process findings: DD-010 and DD-500
recurrences, new DD-501.

## Concern evidence

Refinement was not needed. There are three slices, each one reader's
red/green loop with one to three product lines (premise 3). This review found
no remaining slice-specific concern. The Scala boundary change follows the
seed's boundary assumption and is pinned by its own row. It is not a concern.
