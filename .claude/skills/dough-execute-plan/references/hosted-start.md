# Start from a hosted launch

A cloud session's launch verified one published revision. Its hosted start
input binds the start command to that revision, so the work is claimed there
or not at all.

## Use the launch's input

Pass `--hosted-start '<JSON>'` to the start command exactly as the launch
supplied it. Never write, complete, or correct that input yourself, and never
start without it by another command. A cloud session without an input may only
continue the claim it already holds. Report the receipt's `requestedRevision`
and `observedRevision`, whatever its `status`.

Act on these refusals:

- `hosted-start-refused`: the input is missing, invalid, or made for another
  request, or the request asks for something hosted work does not allow.
  `problems` names each field. Stop and report them; a new launch from the
  project's board supplies a usable input.
- `hosted-revision-moved`: the target no longer stands at the requested
  revision. Nothing is claimed, and a workspace this start created is gone.
  Stop; working from the newer revision needs a new launch.

## Take queued work for execution

Supply `--mode plan`, or `--mode story-branch`. Hosted work always uses a
story branch, so a plan that decides Trunk Mode or contradicts itself is
refused until it is revised and published. `--admit` is not available.

After `unpublished`, rerun the same command, or
[resume with its recovery coordinates](execution-location.md#read-and-recover-the-start-result)
and the same input. It recovers the claim and its story branch if the remote
accepted the claim. Otherwise it offers the same commit again only while the
target stands at the requested revision.

The launch's Start also authorizes the finished story branch's
[integration](../../dough-story-wrap-up/references/story-branch-integration.md)
into the target, once the project's normal checks pass. Keep every increment
and the closure on the story branch until then.
