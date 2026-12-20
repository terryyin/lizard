# CI runtime setup

Use Node 20+ and Git in the selected execution checkout. Apply this project's
tooling wrapper when needed. Cursor and Claude Code also need a POSIX host
with `ps` and signals. Their hooks must find Node directly.

Resolve the installed skill in that checkout: `.claude/skills/dough-execute-plan`
on Claude Code, or `.agents/skills/dough-execute-plan` on Codex and Cursor.
Require the runtime entry point to exist. Resolve symlinks in the checkout and
runtime paths and verify the runtime belongs to that exact checkout. If either
check fails, stop observation setup and report the checkout and candidate
runtime path. Use the verified checkout as the launch working directory. Quote
paths containing spaces and replace example placeholders before execution.

## Select CI

Resolve the repository and `BRANCH` from the authorized push destination.
Read `.planning/open-dough.json` before checking provider requirements. Keep
the project's CI configuration fixed during observation.

- An absent configuration file, absent `ciAdapter`, or `ciAdapter: []` selects
  GitHub Actions. Require authenticated `gh` with read access to that
  repository. Verify a push-triggered workflow for the target branch.
- A nonempty `ciAdapter` argument array selects the project's command. Verify
  it and its endpoint access from the execution checkout and confirm its
  selected check observes pushes to the authorized target.

For GitHub Actions, use `DOUGH_CI_WORKFLOW`, then the project's `ciWorkflow`,
then `ci.yml`. Verify the selector from the execution checkout with its
configured environment:

```sh
node '/ABSOLUTE/RESOLVED/SKILL/scripts/ci-github-diagnostic.mjs' workflow OWNER/REPO
```

Compare any configured `DOUGH_CI_WORKFLOW_NAME` with the printed `name`.
If they differ, report the mismatch and stop observation setup. Carry the
configured environment into the launch. If overriding `DOUGH_CI_MAILBOX_ROOT`,
use the same absolute path for the launcher and hooks.

Observe one push-triggered CI check per execution. For an unsupported mode or
failed provider setup, report the coverage gap and continue execution without
claiming observation. A project's `integratedStateCompletion` setting can
make a later successful snapshot eligible at
[completion](ci-completion-wait.md#completion-command-and-receipt-mechanics),
and with `ciAdapter` its `ciPushExclusion` setting lets a revision the CI
skipped inherit its nearest ancestor's attempt.

Record the selected source and, for GitHub, the verified selector and any
configured display name alongside the observer identity. Use the active plan
for planned work and the conversation for quick work. Recover and close the
old observer before replacing it.

## Verify host-bridge readiness

Use the [Cursor or Claude Code adapter](ci-notify-hosts.md) to probe the host
before starting the observer. Use the [yielded adapter](ci-notify-codex.md) on
Codex. When readiness is missing, report it and leave the host settings as
configured.
