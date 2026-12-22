// The start of Open Dough work on a cloud host, bound to the published
// revision its launcher verified. Owns recognizing a hosted process and
// matching its launch's input (`./hosted-start-input.mjs`) to the command's
// request and checkout. Claiming the work at that revision stays with each
// start command.
import {
  describeProblems,
  hostedStartFlag,
  parseHostedStart,
} from "./hosted-start-input.mjs";
import { configuredValues, git } from "./publication-git.mjs";

// Stop statuses a start command reports for a hosted start: its input is
// missing, invalid or contradicted; or the target is no longer at the
// requested revision.
export const hostedStartRefused = "hosted-start-refused";
export const hostedRevisionMoved = "hosted-revision-moved";

// The cloud host running this process, or undefined in a local one. Codex's
// CODEX_CI, CODEX_SESSION_ID and CODEX_THREAD_ID also exist locally.
function cloudHostOf(environment) {
  if (environment.CLAUDE_CODE_REMOTE === "true") return "claude";
  if (environment.CODEX_CAAS_SESSION_ID || environment.CODEX_ENVIRONMENT_ID)
    return "codex";
  return undefined;
}

// Reads a start command's hosted start: undefined for a local start,
// otherwise `{ input }`, `{ problems }` for an unusable or contradicting
// input, or `{ problems, missing: true }` for a hosted process given none.
// `request` carries the command's own `identity`, `target` and `workflow`.
function readHostedStart(value, request, environment) {
  if (value === undefined) {
    const host = cloudHostOf(environment);
    if (!host) return undefined;
    const error = `missing; this ${host} cloud session can start work only from its launch's hosted start input`;
    return { missing: true, problems: [{ field: hostedStartFlag, error }] };
  }
  const { input, problems } = parseHostedStart(value);
  if (!input) return { problems };
  for (const field of ["identity", "target", "workflow"])
    if (input[field] !== request[field])
      problems.push({
        field,
        error: `is ${input[field]}, but this command starts ${request[field]}`,
      });
  return problems.length > 0 ? { input, problems } : { input };
}

const gitHubUrls = [
  /^https:\/\/(?:[^/]*@)?github\.com\/([^/]+)\/([^/]+?)(?:\.git)?\/?$/i,
  /^ssh:\/\/(?:[^/]*@)?github\.com(?::\d+)?\/([^/]+)\/([^/]+?)(?:\.git)?\/?$/i,
  /^(?:[^/:]*@)?github\.com:\/?([^/]+)\/([^/]+?)(?:\.git)?\/?$/i,
];

// The "owner/name" a GitHub remote URL addresses, or undefined.
function gitHubRepositoryOf(url) {
  for (const pattern of gitHubUrls) {
    const [, owner, name] = pattern.exec(url) ?? [];
    if (owner) return `${owner}/${name}`;
  }
  return undefined;
}

// Why `checkout`'s `remote` is not the input's repository, as problems. Reads
// the configured URLs, before any `insteadOf` rewriting, including a separate
// push URL. A URL can carry credentials, so no error repeats one.
async function hostedRepositoryProblems(checkout, remote, input) {
  const urls = [
    ...(await configuredValues(checkout, `remote.${remote}.url`)),
    ...(await configuredValues(checkout, `remote.${remote}.pushurl`)),
  ];
  const refused = (error) => [{ field: "repository", error }];
  if (urls.length === 0) return refused(`remote ${remote} has no URL`);
  for (const url of urls) {
    const actual = gitHubRepositoryOf(url);
    if (!actual) return refused(`remote ${remote} is not a GitHub repository`);
    if (actual.toLowerCase() !== input.repository.toLowerCase())
      return refused(
        `is ${input.repository}, but remote ${remote} is ${actual}`,
      );
  }
  return [];
}

// `readHostedStart` for a start reading `repository`, also matching the input
// to that checkout's `remote`. Without a repository, the command's own
// workspace selection refuses the request.
export async function matchHostedStart(value, request, environment, checkout) {
  const hosted = readHostedStart(value, request, environment);
  const { repository, remote } = checkout;
  if (!hosted?.input || hosted.problems || !repository) return hosted;
  let problems;
  try {
    problems = await hostedRepositoryProblems(repository, remote, hosted.input);
  } catch (error) {
    problems = [{ field: "repository", error: error.stderr || error.message }];
  }
  return problems.length > 0 ? { ...hosted, problems } : hosted;
}

// The receipt fields of a start refused for `problems`.
export function hostedProblemFields(problems, input) {
  return {
    ...(input ? { requestedRevision: input.revision } : {}),
    problems,
    error: `${describeProblems(problems)}; nothing was started`,
  };
}

// The receipt fields naming the revision a launch requested and the one the
// start observed on the target.
const hostedRevisions = (requested, observed) => ({
  requestedRevision: requested,
  observedRevision: observed,
});

// `result` with the revisions of a start given `input`. A claim, also one not
// yet confirmed (`claimed`), stands on the requested revision; otherwise the
// start observed the fetched target, if it got that far.
export function withHostedRevisions(input, result, claimed, fetched) {
  const requested = input?.revision;
  if (requested === undefined) return result;
  const observed = claimed ? requested : fetched;
  return {
    requestedRevision: requested,
    ...(observed ? { observedRevision: observed } : {}),
    ...result,
  };
}

// The fields of the stop for a target whose tip `observed` is not the
// requested revision, or undefined while it is. `ref` names the target and
// `nothing` says what the start did not do.
export function movedRevisionFields(input, observed, ref, nothing) {
  const requested = input?.revision;
  if (requested === undefined || requested === observed) return undefined;
  return {
    ...hostedRevisions(requested, observed),
    error: `${ref} is at ${observed}, not the requested ${requested}; ${nothing}`,
  };
}

// The commit message trailer tracing a claim to its launch.
const launchTrailer = "Hosted-Launch";
export const hostedLaunchLine = ({ launch }) => `${launchTrailer}: ${launch}\n`;

// The launch and requested revision the claim commit `sha` was made for, or
// undefined for a claim no hosted start made. Its parent is that revision.
async function hostedClaim(checkout, sha) {
  const format = `--format=%P%n%(trailers:key=${launchTrailer},valueonly)`;
  const { stdout } = await git(checkout, "log", "-1", format, sha);
  const [revision, launch] = stdout.split("\n");
  return launch ? { revision, launch } : undefined;
}

// Whether the start given `input` made the claim commit `sha`.
export async function isHostedClaimOf(checkout, sha, input) {
  const claim = await hostedClaim(checkout, sha);
  return claim?.revision === input.revision && claim.launch === input.launch;
}

// The published claim `sha` as `{ revisions, problems }`: the receipt
// revisions its hosted start recorded, if one made it, and why `input`, when
// given, was made for another start. `held` names the claim in an error.
export async function matchHostedClaim(checkout, sha, input, held) {
  const claim = await hostedClaim(checkout, sha);
  const problems = ["revision", "launch"]
    .filter((field) => input && input[field] !== claim?.[field])
    .map((field) => ({
      field,
      error: `is ${input[field]}, but ${held} ${sha} was started for ${claim?.[field] ?? "none"}`,
    }));
  const revisions = claim && hostedRevisions(claim.revision, claim.revision);
  return { revisions, problems };
}

// Removes the clean workspace and branch a refused start created at
// `startingRevision`.
export async function removeCreatedWorkspace(
  repository,
  { workspace, branch, startingRevision },
) {
  await git(repository, "worktree", "remove", workspace);
  const ref = `refs/heads/${branch}`;
  await git(repository, "update-ref", "-d", ref, startingRevision);
}
