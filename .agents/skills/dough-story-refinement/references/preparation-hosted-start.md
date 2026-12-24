# Start preparation from a hosted launch

[Use the launch's input](../../dough-execute-plan/references/hosted-start.md#use-the-launchs-input)
with the preparation `start`, including its refusals. They leave nothing
assigned. Besides them and the statuses in
[Announce the preparation assignment](preparation-assignment.md#announce-the-preparation-assignment),
act on `unpublished` with a `candidateSha`: rerun the same command, which
continues the announcement if the remote accepted it and otherwise offers it
again only while the target stands at the requested revision.
