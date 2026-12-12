# Count C-family ternary arms across commas

**Identity:** SEED-088#c-family-ternary-comma

**Source:** [Count C-family ternary arms across commas](../../seeds/SEED-088-c-family-ternary-comma.md#c-family-ternary-comma), from [PR #734](https://github.com/terryyin/lizard/pull/734) at `15648a468c42d911422796555955e7b43ea58229` and [the author's report about shared headers](https://github.com/terryyin/lizard/pull/734#issuecomment-7482343691).

## Goal and scope

Keep nested ternaries in the correct arm across commas and closing
delimiters. Preserve C and C++ parameter names and existing expression
boundaries in the shared reader and extension. Objective-C cases in the
proposal are controls for the affected profile.

## Decisive premises

On 2026-12-12, compared `46c9bee88f216f843bba5f1f170eae226e25d851`
with its merge tree against the reviewed PR head. Used
`FileAnalyzer(get_extensions([Cognitive()])).analyze_source_code` for
cognitive complexity and the default `analyze_file` entry point for
parameter names.

- `return allowed ? record_access(), cached ? saved : fresh : 0;`
  scores 2 on trunk and 3 on the PR in both `.c` and `.cpp`. The latter
  is expected. The following function keeps its range and metrics.
- The following valid C++17 source scores 1 on trunk. The PR scores 3
  when the filename ends in `.cpp` and 2 when it ends in `.h`. Expect 3
  in both. A separate valid C control,
  `return (ready ? 1 : operator, cached ? 2 : 3);` with integer parameters,
  scores 2 on both revisions in both `.c` and `.h`. Expect 2.
- For `int choose(int array<:2:>, int count) { return count > 0 && array<:0:>; }`,
  Clang accepts the C11 source. The default analyzer reports parameter
  names `['array', 'count']` on trunk and `['2', 'count']` on the PR.
  The corrected candidate must report `['array', 'count']`. Review the
  accompanying token-count change, 27 to 23, against the equivalent
  spelling with square brackets before accepting any tokenizer change.
- The PR's focused cognitive tests passed (218 tests). The failing
  controls above were outside that suite.

```cpp
struct Cache {};
bool operator,(Cache, Cache);
using Compare = bool (*)(Cache, Cache);

int choose(bool ready, Compare compare) {
    return ready ? 1 : compare == &operator, ? 2 : 3;
}
```

## Current decisions

The brace counter already tracks the active arm through
`_Frame.conditional_alternate` and `_BraceCounter._conditional_alternate`.
Start from that owner. The proposal adds another frame kind and a second
colon transition. Check lexical context for the overloaded operator
against the valid C control before carrying punctuation changes into the
shared tokenizer. Use the domain terms in
[ADR 0001](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Ordered slices

### 1. Preserve ternary nesting and delimiters across commas

Type: Behavior

Status: planned

| Promise | Observable proof |
| --- | --- |
| True-arm commas keep the enclosing ternary open. | Assert 3 for the PR's original `.c` and `.cpp` examples and preserve the following function's identity, range, CCN, and cognitive complexity. Keep the existing dual-arm, peer-comma, control-header, initializer, GNU omitted-middle, and Objective-C message controls. |
| C++ `.h` treats overloaded `operator,` as part of the expression, while C `.h` still recognizes an ordinary comma. | Require the C++ example to score 3 under both filenames and the C control to score 2 under both filenames. |
| Default analysis preserves public parameter names for digraph brackets. | Compare the valid C digraph and square-bracket sources through `analyze_file`. Assert `array` and `count` and verify ranges, CCN, NLOC, and token counts against trunk and the ordinary-bracket control. |

Run the focused extension and reader tests, then `nix develop -c python -m pytest`
and `nix develop -c make`. Qualify the exact corrected revision against
current trunk on the affected cognitive API and broad CLI workloads.
Include the default analyzer and parameter API if tokenizer changes
remain. Use the guarded hosted checks and merge path in Lizard Process PR.

## Plan review

The examples and proof fit one behavior slice. A review is still needed
of an actual candidate that distinguishes the C and C++ header cases
without the observed default-analyzer regression. The contributor's
current implementation leaves both checks unresolved.
