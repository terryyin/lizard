// The gaps a lead reading (./ci-proof-leads.mjs) states in its evidence: a
// summary the project retains elsewhere, read from a file and checked
// (./ci-proof-check.mjs); why CI could not answer; why a read gave no usable
// summary; and how the attempt's revision relates to the requested one by
// local Git (./ci-proof-revisions.mjs).
import { readFileSync, statSync } from "node:fs";
import { defaultAdapterTimeoutMs } from "../../dough-execute-plan/scripts/ci-command-run.mjs";
import {
  GitHubAcquisitionFailed,
  GitHubAcquisitionHeld,
} from "../../dough-execute-plan/scripts/ci-github-actions.mjs";
import { askedOf, identityOf } from "./ci-proof-attempts.mjs";
import { checkedRetainedSummary, checkedSummary } from "./ci-proof-check.mjs";
import { SUMMARY_READ_LIMIT_BYTES } from "./ci-proof-contract.mjs";
import { changedPaths, commitsBetween } from "./ci-proof-revisions.mjs";

export function fileSummary(file, repository, attempt) {
  let text;
  try {
    if (statSync(file).size > SUMMARY_READ_LIMIT_BYTES)
      return { why: "too-large", limitBytes: SUMMARY_READ_LIMIT_BYTES };
    text = readFileSync(file, "utf8");
  } catch (error) {
    return { why: "unreadable", problem: error.message };
  }
  let value;
  try {
    value = JSON.parse(text);
  } catch {
    return { why: "not-json" };
  }
  return attempt
    ? checkedSummary(value, askedOf(repository, attempt))
    : checkedRetainedSummary(value, repository);
}

export const namedBy = (summary) => ({
  runId: summary.runId ?? summary.attemptId,
  ...(summary.attemptId === undefined
    ? { runAttempt: summary.runAttempt }
    : { attemptId: summary.attemptId }),
  revision: summary.revision.toLowerCase(),
  status: "unconfirmed",
  conclusion: null,
});

export function refusalText(read, attempt) {
  const asked = attempt
    ? `${identityOf(attempt)} at ${attempt.revision}`
    : "this project's";
  const reasons = {
    "no-artifact": () => "the run kept no summary artifact for this attempt",
    expired: () => "the attempt's summary artifact has expired",
    "several-artifacts": () =>
      "the run keeps several summary artifacts for this attempt, so its proof is ambiguous",
    "unreadable-listing": () => "GitHub's artifact listing could not be read",
    "too-large": () =>
      `the summary is larger than the ${read.limitBytes} bytes a reading reads`,
    "unopenable-archive": () =>
      `the summary artifact could not be opened: ${read.problem}`,
    "not-json": () => "the summary is not JSON",
    unreadable: () => `the summary file could not be read: ${read.problem}`,
    invalid: () =>
      `the summary is not valid by the CI proof contract: ${read.problems.slice(0, 3).join("; ")}`,
    mismatched: () =>
      `refused: the summary names ${read.names} ${JSON.stringify(read.value)}, not ${asked}`,
    "adapter-unavailable": () =>
      `the CI adapter has no proof for this attempt: ${read.unavailable}`,
  };
  return reasons[read.why]();
}

export async function compatibilityOf(
  root,
  revision,
  requested,
  ancestry,
  paths,
) {
  const relation = await ancestry(revision);
  if (relation === "requested")
    return { text: "the attempt tested the requested revision", changed: [] };
  if (relation === "unknown")
    return {
      text: "local Git does not have the attempt's revision; fetch it to compare in-scope paths",
      changed: [],
    };
  const changed = await changedPaths(root, revision, requested, paths);
  const counted = `${changed.length || "no"} in-scope path${changed.length === 1 ? "" : "s"} changed`;
  if (relation === "other")
    return {
      text: `the attempt's revision is not an ancestor of the requested revision; ${counted} between them`,
      changed,
    };
  const commits = await commitsBetween(root, revision, requested);
  return {
    text: `earlier: the attempt's revision is an ancestor of the requested one, ${commits} commit${commits === 1 ? "" : "s"} before it; ${counted} since`,
    changed,
  };
}

export function failureText(error) {
  if (
    error instanceof GitHubAcquisitionFailed ||
    error instanceof GitHubAcquisitionHeld
  )
    return error.message;
  if (!(error instanceof Error)) return String(error);
  const { code, killed, stderr } = /** @type {any} */ (error);
  if (killed === true)
    return `it gave no answer within ${defaultAdapterTimeoutMs / 1000} s`;
  if (typeof code !== "number") return error.message;
  const line = String(stderr ?? "")
    .split("\n")
    .map((text) => text.trim())
    .filter((text) => text !== "")
    .at(-1);
  return `it exited with status ${code}${line === undefined ? "" : ` (${line})`}`;
}
