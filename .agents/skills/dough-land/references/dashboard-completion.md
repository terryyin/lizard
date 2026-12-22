# Report a dashboard-started closure

Use only the reporting command and launch context explicitly supplied to this
invocation. Without them, follow the ordinary native response and make no
dashboard contact. Do not discover a dashboard, infer a session from the workspace,
or reconstruct missing launch context. If an invocation says dashboard reporting
is required but its command/context is missing, report that gap locally; never
claim acknowledged completion.

Before retirement removes a checkout, retain the supplied absolute reporting
command, a surviving working directory, and any attention-message file outside
that checkout. Run the command from the surviving directory.

After publication, observation/shutdown, refresh, and retirement have settled under
their existing gates, settle the exact final response using
[completion attention](completion-attention.md). Then make this reporting command
the final operation:

- Completed with nothing requiring attention: append `--outcome completed`, with
  no message file, to the supplied reporting command.
- Completed with attention: write the exact useful native response to a surviving
  file, then append `--outcome completed --message-file <absolute file>`.
- With either completed form, add `--next-story <identity>` for the story that
  [completion attention](completion-attention.md#name-the-next-story) names.
- Failed, held, or unfinished work: write the exact useful reason and next action
  to a surviving file, then append `--outcome unfinished --message-file <absolute file>`.
  Missing required context, unaccepted or superseded candidates, unpublished required
  closure, unconfirmed shutdown, and held retirement cannot report quiet completion.

Wait for a matching receipt. A `pending-native-session` receipt confirms this
launch only until its native session is confirmed. Require a receipt even when
the command exits successfully or the native response is visible.

After the receipt, give the ordinary minimal native response; with attention, give
exactly the response submitted. Do not perform more substantive work after reporting.
If delivery fails or acknowledgment is lost, retain the exact submission and
run the printed `Retry reporting only` command (or append
`--retry <retained completion file>` to the supplied command). Wait for the
matching receipt. Repeat only reporting. Report any delivery that remains
unacknowledged locally and retain its recovery command. For a later substantive
report, use the ordinary outcome and message arguments.

## Retain the launch landing

When a dashboard-started launch supplies a `landing-context.json`, retain that
original launch's file outside the checkout and supply it to the publication
that first lands this launch's work on the authorized trunk target. Reuse the
original file through retries and resumes. Omit landing context for execution
branch publications and subsequent trunk publications. If the dashboard launch
supplies no landing context, report that the comparison is unavailable and use
the supplied completion reporting context when present.

For an owned suffix, such as a one-shot result, pass
`--landing-context <supplied absolute file>` to the installed
`execution-increment-delivery.mjs deliver` command. Supply the same path as
`landingContext` when calling `publishExecutionIncrement` directly or through
`publishSessionClose`. Pass the same input to the `publication-resume.mjs` API
or `execution-increment-resume.mjs resume` and supply the retained candidate and
`--suffix-base` when resuming. For a Story Branch integration, pass the same flag
to the installed `history-preserving-publication.mjs integrate` command.

After remote acceptance, inspect `landing.state` before refresh, CI finish
duties or retirement. A matching `recorded` or `pending-native-session` receipt
confirms capture of this launch's accepted comparison. For `unacknowledged`,
keep Git acceptance, retain and run the exact reporting-only retry command
from a surviving working directory, and wait for its matching receipt. Report
any unresolved capture separately from publication and completion.
