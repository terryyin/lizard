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
{"schemaVersion":1,"refinement":"not-refined","approach":"unselected"}
```

**Goal:** A Go function declared without a body, such as an assembly stub or a
`go:linkname` declaration, no longer hides the function after it.

**Beneficiary:** Lizard users who analyze Go code with assembly or linked
functions, where a complex function can now go unreported.

**Observed on master `e184e5fe`:** the declaration takes the next `{` as its own
body. The next function is missing, and its lines and complexity are reported
under the name of the declaration.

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

**Key examples:**

- The same happens with parameters and results (`func add(a, b int) int`), a
  method, a named result list, a blank line or a comment after the declaration.
- Two declarations in a row: the first one takes the body of `d`.
- A `type T struct { ... }` between the declaration and `d` also hides `d`.
- A `var x = map[string]int{...}` in between does not hide `d`, but `asm2` is
  reported with the lines of the `var`.
- A result type with braces keeps working: `func f() struct{ a int } { ... }` and
  `func f() interface{} { ... }` are one function with a body.

**To decide in refinement:** whether the declaration itself is reported. Today
one at the end of a file is not, which is what the table above assumes.

**Source:** found during SEED-099#ad-hoc-work; its record is at commit
`078f8f80`, `.planning/seeds/SEED-099-ad-hoc-work.md`.
