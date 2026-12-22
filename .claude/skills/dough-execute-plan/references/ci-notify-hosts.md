# Cursor and Claude Code notification adapters

Use this adapter on Cursor or Claude Code after [runtime setup](runtime-setup.md).
Follow [CI observation and repair](ci-monitor.md) for shared decisions.

## Verify the host bridge once per execution

Run this probe from the checkout root with the coordinator's normal Shell or
Bash tool:

```sh
node '/ABSOLUTE/RESOLVED/SKILL/scripts/ci-mailbox.mjs' probe
```

Proceed only if the host adds separate `CI_MONITOR_READY` context to the
command's `CI_OBSERVER` receipt. Rerun the probe after a host or session change.

If readiness is missing, report unavailable coverage once and continue
execution. Check hook errors, Node PATH, workspace trust or disabled hooks for
diagnosis. Respect approval and trust checks. Retry the probe in a fresh
approved session when registration is present. Leave host settings as
configured and continue without AI polling.

## Start once and continue immediately

After readiness succeeds, launch with the verified runtime setup values:

```sh
node '/ABSOLUTE/RESOLVED/SKILL/scripts/ci-mailbox.mjs' start --execution OWNER/REPO BRANCH
```

Use the authorized target as `BRANCH`. Retain the directory from the
`CI_OBSERVER` receipt. Require the host's `CI observer attached to this
coordinator` context for connected observation. Report missing attachment
as unavailable coverage. Continue immediately. Reuse the directory and
coordinator session across setup, publication, repair and resume.

For `CI observer lost its worker for this coordinator`, report unavailable
coverage once and continue without promising monitoring. Retain the recorded
directory for recovery. Start another observer only through ordinary setup for
a later push. A replacement coordinator first stops the old observer using
its recorded directory. Its next managed `deliver` establishes its own.

For a Claude Code observer claimed with an `agent_id`, pass `--session-json`
with both `session_id` and `agent_id` to `deliver`, `resume` and `finish`.
`CLAUDE_CODE_SESSION_ID` supplies only the session. For other managed delivery
identity inputs, follow [Bind observation](trunk-publication.md#bind-observation).

Use the host's agent message and resume handles under the
[writer pause contract](ci-monitor.md#pause-and-resume-writers).

## Stop for cancellation

For a human-judgment stop, cancellation or coordinator replacement, handle
delivered failures and use the exact recorded directory:

```sh
node '/ABSOLUTE/RESOLVED/SKILL/scripts/ci-mailbox.mjs' stop '/EXACT/RECORDED/MAILBOX'
```

Read the terminal result. Retain unread records and report pending CI as
unobserved. If shutdown is unconfirmed, report it and preserve the recovery
directory. Leave the host hooks registered.

For normal execution completion, use the shared
[completion operation](ci-completion-wait.md#await-the-applicable-revision-at-completion).
Use its receipt for the CI and shutdown decision.
