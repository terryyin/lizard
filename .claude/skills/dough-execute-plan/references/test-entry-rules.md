# Select shared conventions before test work

Use the project established by the task. When choosing or changing a test's
scope, apply [the test boundary rule](../../dough-post-change-refactor/references/refactor-checks.md#choose-the-test-boundary).
When writing or changing scenario steps, assertions, or synchronization, apply
[observable cases](../../dough-post-change-refactor/references/refactor-checks.md#write-observable-cases).
Before authoring or changing tests, identify their project-relative source
paths, including intended paths for new tests. Run the shared selector from
this installation:

```sh
node '<installed-execute-plan>/scripts/test-entry-rules.mjs' \
  --project '<project-root>' --source '<test-source>'
```

Repeat `--source` for additional paths. Resolve `<installed-execute-plan>` to the
directory containing this skill. Use the task's project root for `--project` and
include intended paths before the files exist.

Load only the conventions the selector reports for each source. A builder,
helper, fixture or page object follows the conventions selected for the tests
that consume it. `pageObjects: true` loads
[the page-object convention](../../dough-page-objects/references/convention.md)
when the task concerns browser tests. `makeMe: true` loads
[the MakeMe convention](../../dough-makeme/references/convention.md).

If the selector reports `status: "unresolved"`, report the problem it gives
for the project's `.planning/open-dough.json`. Report unavailable guidance
for a selected convention as unresolved too. Stop the changes that depend on
either unresolved result and continue independent work.

For planned and planless execution, run this check before test-authoring
delegation. Carry source paths, selected conventions and unresolved checks in
the brief. For new tests or changed boundaries, include the intended layer,
entry point and any necessary service substitute. If exact new test paths
emerge during implementation, require the author to check them before
authoring. Recheck when paths or scope change.
Apply the conventions within the authorized test scope.

## Select implicated tests for refactoring

During post-change refactoring, run the same selector with changed-source scope:

```sh
node '<installed-execute-plan>/scripts/test-entry-rules.mjs' \
  --project '<project-root>' --changed
```

When the caller supplies committed dispositions since the last refactor pass,
append `--committed '<revision>'` for each supplied commit, or an explicit Git
range for supplied range dispositions. Read the supplied diffs too. Add
`--path '<source>'` for explicit caller-supplied paths or newly implicated
existing sources.

Use the same convention links and unresolved handling as above. Load each
selected convention once. Correct the implicated tests through existing focused
owners and preserve scenario inputs, expectations and independent evidence.
Recheck selection when refactoring implicates additional paths. Keep the work
within the authorized scope and preserve the practices of other entries.
