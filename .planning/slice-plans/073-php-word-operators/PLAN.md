# Count PHP word operators in the keyword pass

**Identity:** SEED-091#pr-752-php-word-operators

**Source:** [Story and examples](../../seeds/SEED-091-deferred-pr-corrections.md#pr-752-php-word-operators)
and [PR #752](https://github.com/terryyin/lizard/pull/752) at
`d5b9152cc06dcae66d0f0afa58020fbc04f5abd3`.

## Goal and scope

Count `and` / `or` like `&&` / `||` in PHP with a small change to the existing
keyword pass, then decide PR #752. Tokenizer changes, the PR's tokenizer
speedup and its five constructed edge cases are out.

## Current decisions

- Correct the contributor's branch, which allows maintainer edits. Merge master
  into it, restore master's `generate_tokens`, and keep the history. If the
  branch cannot take the push, use a replacement that credits the contributor.
- `PHPReader.preprocess` already finds keywords and tells names from code by
  their neighbors. Extend it there, and replace an operator with a `str`
  subclass spelled `&&` or `||`. Every metric then counts it without a new
  rule, and `_logical_operators` does not change.
- Set `is_word_operator = True` on that subclass. `php_states.py` on master
  already reads it, to keep the name of a closure assigned before `and`.
- A word is a name after `->`, `?->`, `::`, `function` or `&`, next to a `\`
  with no space between, or before `=`, `:` or `;`. A `function` that is itself
  a member name does not count as a declaration.
- Whitespace tells `Or\Rules` from `and \is_readable()`. The prototype
  therefore looks at neighbors before it drops whitespace tokens.
- Keep seven of the PR's twelve new tests. Remove the ambiguous template,
  interpolated and shell text, Unicode identifier, XML instruction and numeric
  operand tests. Say why in the PR.
- Follow the [PR process](../../../.agents/skills/lizard-process-pr/SKILL.md).
  Preparation grants no push, merge or comment authority.
- Names follow [ADR 0001, Ubiquitous language for Lizard domain concepts](../../../docs/adrs/0001-ubiquitous-language-accepted.md).

## Decisive premises

Observed December 20 under Nix Python 3.9.11 in exports of master `c122a084`,
of merge tree `ecd2c2bc` (`git merge-tree --write-tree c122a084 d5b9152c`, no
conflicts) and of a prototype. The prototype is master with only `php.py`
changed as decided above, 23 lines longer.

| Consuming operation | Result |
| --- | --- |
| `FileAnalyzer` with `cognitive` on the seed's examples | The prototype and the PR both give the seed's values. Master counts no word operator. |
| `FileAnalyzer` with `cognitive`, `nd` and `ns` on 40,772 files of WordPress, Laravel, Symfony, phpMyAdmin, PHP-Parser, PHP_CodeSniffer, Joomla, Drupal, Dolibarr and phpseclib | 213,000 functions and no errors. The PR and the prototype change the same 281 functions from master, with equal values. Function names, lines, NLOC and token counts are equal too. |
| The same call on `` `a && b` ``, `<?cond a && b ?>` and `"{$t["what if"]}"` | Master, the PR and the prototype all count these, with CCN 2. The PR skips only `and` and `or` there. |
| `python -m pytest` on the prototype with the PR's tests | 4,914 passed, 6 skipped. The five tests named above fail, and nothing else. |
| `make pep8` on the prototype | Passes after one long `keywords` line was split. The PHP tests then gave the same result as above. |
| `gh pr view 752` | Open, maintainer edits allowed, checks pass with web skipped. |

**Open: the cost.** One `api` launch of the prototype against master, on 2,865
PHP files on a busy host, gave −0.81% to +3.00%. One launch is only a screening
result. Slice 2 settles the cost before the PR is accepted.

## Ordered slices

### 1. Count `and` and `or` as decisions

Type: Behavior

Status: done

Behavior: Given a PHP function that joins conditions with `and` or `or`, when
Lizard analyzes it, CCN and cognitive complexity equal those of the same
function with `&&` or `||`. Names spelled the same way add nothing.

Proof: the seven retained tests and the seed's key examples in
`testPHPMemberNames.py`. Add the cases they miss: `case Or;` and `h(and: $x)`.
The counting tests discriminate, because master gives `$ready and $reviewed`
CCN 1. The existing PHP tests keep function boundaries and closure names.

Result, December 21: local commit `2796d7b9` (tree `3341da2e`) on the PR head
`d5b9152c` merged with master `1b0d1016`. It is not pushed yet, because the
contributor's branch needs the developer's go-ahead.

- `generate_tokens` equals master's. `php.py` is master's plus 29 lines,
  minus 6.
- `python -m pytest`: 4,965 passed, 6 skipped. `make`: exit 0.
- The seed's examples, `case Or;`, `h(and: $x)`, `function &or()` and `?->and`
  are observed in `Test_PHP_logical_operators`. Refactoring moved that class
  to `testPHPLogicalOperators.py`, because `testPHPMemberNames.py` had passed
  250 lines. Master `1b0d1016` gives `$ready and $reviewed` CCN 1 and
  cognitive complexity 0.
- On the 2,033 files of slice 2's PHP corpus, every function's name, lines,
  NLOC, tokens, CCN, cognitive complexity, `nd` and `ns` equal the PR head's.

Learning: looking at neighbors before dropping whitespace, as the prototype
did, doubled the cost of `preprocess`. That is about 3.8% of PHP API time on
that corpus, taking the minimum of 40 repeats. The delivered pass filters
whitespace first, as master does. Only for a word spelled `and` or `or` does it
read the unfiltered tokens, to see whether a `\` touches it. That measured
about 0.7%. Slice 2 still owns the bound.

### 2. Show that PHP analysis stays fast enough

Type: Behavior

Status: done

Behavior: Given the corrected candidate merged with current master, when Lizard
analyzes PHP through the API or a mixed tree through the CLI, the paired 95%
upper slowdown bound is below 3%.

This is the probe for the open premise. If a bound is not met, slice 3 does not
start. Look first at `preprocess`, which now checks whitespace tokens against
the keywords, and repeat slice 1's proof after any change.

1. Freeze two corpora of UTF-8 files before timing. PHP: PHP-Parser's `lib/`
   and Laravel's `src/`. Mixed: the same files plus Lizard's own packages.
2. Run 12 fresh launches each of `api` on the PHP corpus and `cli` on the mixed
   one, in rotation, with a new `--out` each.

Proof: `combine_launches.py` reports `passes` for both comparisons under the
[performance rules](../../../.agents/skills/lizard-process-pr/references/performance.md).

Condition: a quiet host on AC power with nothing else running, for 24 launches
of a minute or more. Check `uptime`, `pmset -g batt` and other Lizard sessions,
because several sibling stories need this host for timing. On a busy host,
defer this slice.

Result, December 22: both comparisons pass. Master `1b0d1016` against the
slice 1 tree `3341da2e`, 12 fresh launches each in rotation, Python 3.9.11 on
this host on AC power, after the timing series of #822, #745 and #861.

| Corpus | Workload | Change | Combined 95% interval |
| --- | --- | --- | --- |
| PHP: 2,033 files, PHP-Parser `de4244d3` `lib/` and Laravel `82955e4c` `src/` | `api` | +0.43% | −0.11% to +0.97% |
| Mixed: the same plus 142 files of Lizard's packages | `cli` | +0.06% | −0.42% to +0.55% |

The rule written before the first launch replaced two launches, the first of
each comparison, for a mean foreign CPU load above 300%. None was replaced for
its result. The corpus hashes were unchanged afterwards.

Master then moved to `d8072ad5` with #822, #745 and #861. The result is reused
for that merge. Those changes are in `lizard_ext` extensions, which neither
workload loads, in readers of other languages, and in `clike.py` from
`CLikeReader` down. `lizard.py`, `lizard_core`, `code_reader.py`,
`token_pattern.py`, `python.py`, `php_states.py` and `CCppCommentsMixin` are
unchanged, so both sides run the same code as timed, apart from `php.py`.

The developer authorized pushing to the contributor's branch, commenting and
merging PR #752 if this slice passed.

### 3. Give PHP users the result and the contributor a decision

Type: Behavior

Status: done

Behavior: When a PHP function uses `and` or `or`, Lizard on master counts it.
PR #752 is merged, or stays open with a reproducible reason.

1. Refresh the PR head, discussion, checks and master. Review the whole diff
   against the current decisions.
2. Run the full checks below on the final candidate. Merge with the exact head
   SHA as guard once required hosted checks pass and merging is authorized.
3. Confirm the seed's key examples through `analyze_file` on updated master.

Proof: those examples on the merged revision, and the passing hosted checks on
the merged head.

Result, December 22: PR #752 is merged as `0f33342e`, guarded on head
`aec02cde`, with the developer's approval. That head is ours, pushed to the
contributor's branch: master `d8072ad5` merged into the slice 1 commit
`2796d7b9`. Against master it changes `php.py`, `php_helpers.py`,
`testPHPMemberNames.py` and the new `testPHPLogicalOperators.py`, nothing else.

- `python -m pytest` at `aec02cde`: 5,007 passed, 6 skipped. `make`: exit 0.
  Hosted build and ci-proof passed there, web skipped.
- Through `FileAnalyzer` with `cognitive` on `0f33342e`, every key example of
  the seed gives the stated value.
- The contributor has the reasons for the correction, the five removed tests
  and the dropped tokenizer speedup in
  [one comment](https://github.com/terryyin/lizard/pull/752#issuecomment-7920149493).

## Verification

```sh
nix develop -c python -m pytest -q test/test_languages/testPHPLogicalOperators.py test/test_languages/testPHPMemberNames.py test/test_languages/testPHP.py test/test_languages/testPHPModernFeatures.py test/test_languages/testPHPFunctionRecognition.py
nix develop -c python -m pytest
nix develop -c make
```

The full runs are required by [AGENTS.md](../../../AGENTS.md) and the PR
process.

## Plan review

Slice-plan refinement was not needed: one correction, one measurement and one
PR decision, each with its own proof. The only remaining concern is the open
cost premise, which slice 2 bounds.

## Execution complete

Product advice: no change. The word operators have one owner, the keyword
pass in `PHPReader.preprocess`, and every metric reads them as `&&` or `||`.
On 1,415 WordPress files (`e7dfdb9a`, `wp-includes` and `wp-admin`), merged
master `0f33342e` gives every one of 12,195 functions the same name, lines,
NLOC, tokens, CCN, cognitive complexity, `nd` and `ns` as the contributor's
head `d5b9152c`. It differs from master `d8072ad5` in 21 functions, in
complexity only. `and\name()` written without a space stays uncounted, as on
the contributor's head. Faster PHP tokenizing is left for a separate PR, and
the contributor has been told.
