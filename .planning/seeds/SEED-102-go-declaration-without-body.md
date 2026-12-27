---
id: SEED-102
status: active
scope: one story
---

# SEED-102 — Report the Go function that follows a declaration without a body

<a id="go-declaration-without-body"></a>

### Report the Go function that follows a declaration without a body

**Identity:** SEED-102#go-declaration-without-body
```json dough-story-state
{"schemaVersion":1,"refinement":"refined","approach":"planned","plan":"../slice-plans/085-go-declaration-without-body/PLAN.md","assessment":"ready","reasons":[],"basis":{"document":"93e0a0deed798e215e79b28c144f9ef07caab88d47932292736f5eeda1146b7e","plan":"90180397383a9dc4854eb6e4ba6ffe94453a58ad7f9df665bed30dec695303fa"}}
```

**Goal:** A Go function declared without a body, such as an assembly stub or a
`go:linkname` declaration, no longer hides the function after it. Lizard users
who analyze Go code with assembly or linked functions see every function that
has a body under its own name, lines and complexity.

**Scope:**

- A Go function or method declaration without a body ends where the
  declaration ends. It takes no later `{` as its body.
- The declaration itself is not reported, as at the end of a file today and as
  in the other languages (decided 2026-12-26).
- Code after the declaration is read as if the declaration were absent: the
  next function, `type` and `var` keep their own results.
- A declaration with a body keeps its result, including a result type with
  braces and a signature that spans lines.

**Scope limits:**

- A declaration without a body whose result is an array with a braced length,
  `func f(h Header) [unsafe.Sizeof(Header{})]byte`, stays reported as one line
  with CCN 1 (the #846 tests). Considered and left as it is; the two shapes
  differ until someone asks for one rule.
- What a `#lizard forgives` comment does around the declaration is not promised.
- Other languages built on the same reader base are not promised.

**Key examples:** on master `985e59e7`, `Actual` is observed.

```go
package p
func asm2()
func d(x int) int {
	if x > 0 {
		return 1
	}
	return 0
}
func e() {}
```

| | Reported (name, lines, CCN) |
|---|---|
| Actual | `asm2` 2-8, 2; `e` 9-9, 1 |
| Expected | `d` 3-8, 2; `e` 9-9, 1 |

Each line below replaces line 2 or is added after it. `d` and `e` are expected
as in the table, and nothing else.

- Parameters and results: `func add(a, b int) int`. A method with named
  results: `func (t *T) m(a int) (n int, err error)`. Type parameters:
  `func g[T any](a T) T`.
- A blank line or a comment after the declaration.
- Two declarations in a row. Today the first takes the body of `d`.
- `func a(); func d(x int) int {` on one line.
- A `type T struct { a int }` after the declaration. Today `d` is missing.
- A `var x = map[string]int{"a": 1}` after the declaration. Today `asm2` is
  reported with the lines of the `var`.
- A result type with braces and no body: `func f() struct{ a int }`. Today `f`
  takes the body of `d`.

These keep today's result:

- `func f() struct{ a int } { ... }` and `func f() interface{} { ... }` are one
  function with a body.
- A result list that spans lines, `func f() (` ... `) {`, is one function from
  the `func` line to its closing brace.
- A declaration without a body at the end of a file reports nothing.

**Source:** found during SEED-099#ad-hoc-work; its record is at commit
`078f8f80`, `.planning/seeds/SEED-099-ad-hoc-work.md`.
