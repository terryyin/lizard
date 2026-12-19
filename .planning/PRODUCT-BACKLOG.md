# Product backlog

## Near-future direction

Maintenance, bug fixing, and PR reviews. We accept PRs and issues that fix or improve existing functionality. We also accept PRs and issues that slightly extend the ability of the current behavior, as long as they do not change any external signature or the fundamental behavior.

## Taken

- [Preserve logical AND before assignments inside calls](seeds/SEED-094-parser-review.md#and-before-assignment) — SEED-094#and-before-assignment ([plan](slice-plans/060-logical-and-call-assignments/PLAN.md))
- [Qualify seven JavaScript and TypeScript PRs on a quiet host](seeds/SEED-091-deferred-pr-corrections.md#pr-batch-performance-qualification) — SEED-091#pr-batch-performance-qualification ([plan](slice-plans/062-js-ts-pr-qualification/PLAN.md))

## Backlog list

- [Restore access to the public Lizard analyzer](seeds/SEED-093-website-availability.md#website-availability) — SEED-093#website-availability
- [Qualify the Scala backtick and signature fixes together](seeds/SEED-091-deferred-pr-corrections.md#scala-pr-qualification) — SEED-091#scala-pr-qualification
- [Qualify Rust token counts and nested structures on a quiet host](seeds/SEED-091-deferred-pr-corrections.md#rust-pr-qualification) — SEED-091#rust-pr-qualification
- [Settle the cumulative cost of 22 PRs merged in the December 15 review](seeds/SEED-091-deferred-pr-corrections.md#merged-batch-performance) — SEED-091#merged-batch-performance
- [Qualify the remaining parser fixes on a quiet host](seeds/SEED-094-parser-review.md#qualify-parser-prs) — SEED-094#qualify-parser-prs
- [Count TypeScript call type arguments without losing keyword-named methods](seeds/SEED-091-deferred-pr-corrections.md#pr-800-ts-call-type-arguments) — SEED-091#pr-800-ts-call-type-arguments
- [End Kotlin expression bodies through the existing continuation pattern](seeds/SEED-091-deferred-pr-corrections.md#pr-770-kotlin-expression-bodies) — SEED-091#pr-770-kotlin-expression-bodies
- [Find Rust function bodies after braced return types without a per-token filter](seeds/SEED-091-deferred-pr-corrections.md#pr-703-rust-braced-return-types) — SEED-091#pr-703-rust-braced-return-types
- [Count C# interpolation holes like other C# code](seeds/SEED-091-deferred-pr-corrections.md#pr-667-csharp-interpolation) — SEED-091#pr-667-csharp-interpolation
- [Keep nesting depth through condition blocks with one branch-directive owner](seeds/SEED-091-deferred-pr-corrections.md#pr-822-condition-block-nesting) — SEED-091#pr-822-condition-block-nesting
- [Count PHP `and` / `or` with less tokenizer machinery](seeds/SEED-091-deferred-pr-corrections.md#pr-752-php-word-operators) — SEED-091#pr-752-php-word-operators
- [Distinguish nested declarations from recursion within the cognitive API budget](seeds/SEED-091-deferred-pr-corrections.md#pr-743-recursion-cost) — SEED-091#pr-743-recursion-cost
- [Attribute template decisions to the arrow callback in JSX and TSX](seeds/SEED-091-deferred-pr-corrections.md#pr-745-template-owner) — SEED-091#pr-745-template-owner
- [Keep escaped methods after class fields while preserving continued callbacks](seeds/SEED-091-deferred-pr-corrections.md#pr-811-escaped-members) — SEED-091#pr-811-escaped-members
- [Keep functions with escaped generic return types in the TypeScript report](seeds/SEED-091-deferred-pr-corrections.md#pr-838-escaped-generic) — SEED-091#pr-838-escaped-generic
- [Ignore type member names when counting modified CCN in generic calls](seeds/SEED-091-deferred-pr-corrections.md#pr-845-modified-ccn) — SEED-091#pr-845-modified-ccn
- [Detect recursion through each language's receiver syntax via the existing owner](seeds/SEED-091-deferred-pr-corrections.md#pr-729-receiver-recursion) — SEED-091#pr-729-receiver-recursion
- [End Ruby nesting depth at statement and block boundaries without slowing Ruby analysis](seeds/SEED-091-deferred-pr-corrections.md#pr-781-ruby-nesting-depth) — SEED-091#pr-781-ruby-nesting-depth
- [Keep Go `if` initializers at the enclosing nesting level without slowing Go analysis](seeds/SEED-091-deferred-pr-corrections.md#pr-820-go-if-initializers) — SEED-091#pr-820-go-if-initializers
