// What a done record is: the short published fact that one backlog entry was
// completed, kept beside the backlog after the work's spent history is
// deleted. It holds only facts that outlive cleanup: the work's identity and
// title, when `complete` ran, the developer configured in that workspace, and
// the execution agent, host, and model when the work had an execution agent
// profile, plus any recorded Intent Coverage result. The directory, file name,
// spelling, and retention window have one owner here, as does the refusal of a
// new claim on a completed identity. No filesystem, Git, or Node-only imports,
// so every reader of published records shares it.

import { agentNameOf } from "./product-backlog-agent-identity.mjs";
import { agentHosts } from "./product-backlog-agent-profile.mjs";
import { BacklogError } from "./product-backlog-refusal.mjs";

// Done records live beside the backlog, one file per completed identity.
export const doneRecordDirectory = "done";

// How long a done record stays: `complete` removes records completed more
// than this many days before it runs, and readers leave them out.
const doneRecordWindowDays = 30;

const dayMilliseconds = 24 * 60 * 60 * 1000;

// Characters an identity keeps in its file name. `#` reads as `_`; any other
// character, `_` and `~` among them, is written as `~` and its UTF-8 bytes in
// hex, as is a leading `.`, so each identity has exactly one file name and no
// two identities share one.
const kept = /[A-Za-z0-9.-]/;
const encoder = new TextEncoder();

function escaped(character) {
  return [...encoder.encode(character)]
    .map((byte) => `~${byte.toString(16).toUpperCase().padStart(2, "0")}`)
    .join("");
}

// The file name (within the done-record directory) the record of `identity`
// takes. Completing the same identity again names the same file.
export function doneRecordFileName(identity) {
  const spelled = [...identity]
    .map((character, index) => {
      if (character === "#") return "_";
      if (index === 0 && character === ".") return escaped(character);
      return kept.test(character) ? character : escaped(character);
    })
    .join("");
  return `${spelled}.json`;
}

// The identity whose record takes `fileName`, read from the name alone (for
// a record whose text is no longer at hand), or undefined when no identity
// takes that name.
export function doneRecordIdentity(fileName) {
  if (!isDoneRecordFileName(fileName)) return undefined;
  const bytes = [];
  const spelled = fileName.slice(0, -".json".length);
  for (let index = 0; index < spelled.length; index += 1) {
    const character = spelled[index];
    if (character === "~") {
      const byte = Number.parseInt(spelled.slice(index + 1, index + 3), 16);
      if (Number.isNaN(byte)) return undefined;
      bytes.push(byte);
      index += 2;
    } else {
      bytes.push(...encoder.encode(character === "_" ? "#" : character));
    }
  }
  let identity;
  try {
    identity = new TextDecoder("utf-8", { fatal: true }).decode(
      new Uint8Array(bytes),
    );
  } catch {
    return undefined;
  }
  return doneRecordFileName(identity) === fileName ? identity : undefined;
}

// The record's path relative to the backlog's directory.
export function doneRecordPath(identity) {
  return `${doneRecordDirectory}/${doneRecordFileName(identity)}`;
}

// Whether a file in the done-record directory can be a done record by its
// name alone; its text decides whether it is a readable one.
export function isDoneRecordFileName(fileName) {
  return /^[A-Za-z0-9._~-]+\.json$/.test(fileName) && !fileName.startsWith(".");
}

const nonEmptyText = (value) => typeof value === "string" && value !== "";

/** @typedef {{ report: string } | { unavailable: string }} IntentCoverage */

/**
 * A record can hold a verbatim report or the reason it is unavailable.
 * @param {unknown} result
 */
export function intentCoverageError(result) {
  if (result === undefined) return undefined;
  if (result !== null && typeof result === "object") {
    const entries = Object.entries(result);
    if (entries.length === 1) {
      const [[kind, text]] = entries;
      if (
        (kind === "report" || kind === "unavailable") &&
        typeof text === "string" &&
        text.trim() !== ""
      )
        return undefined;
    }
  }
  return "intentCoverage requires one non-empty report or unavailable reason";
}

// Whether `value` is a completion time as records spell it: a UTC ISO time
// in exactly the form Date#toISOString writes.
export function isCompletionTime(value) {
  return (
    nonEmptyText(value) &&
    !Number.isNaN(Date.parse(value)) &&
    new Date(value).toISOString() === value
  );
}

function recordFactsError({
  identity,
  title,
  completedAt,
  developer,
  agent,
  host,
  model,
  intentCoverage,
}) {
  if (!nonEmptyText(identity)) return "done record requires an identity";
  if (!nonEmptyText(title)) return "done record requires a title";
  if (!isCompletionTime(completedAt))
    return "done record requires a UTC ISO completion time";
  if (developer !== undefined && !nonEmptyText(developer))
    return "developer must be non-empty text when recorded";
  if (agent !== undefined && agentNameOf(agent) === undefined)
    return `unknown agent: ${agent}`;
  if (agent === undefined && (host !== undefined || model !== undefined))
    return "host and model are recorded only with an agent";
  if (host !== undefined && !agentHosts.includes(host))
    return `host must be one of ${agentHosts.join(", ")}`;
  if (model !== undefined && !nonEmptyText(model))
    return "model must be non-empty text when recorded";
  return intentCoverageError(intentCoverage);
}

// Selects the supported facts for both writing and reading a published record.
function doneRecordFacts({
  identity,
  title,
  completedAt,
  developer,
  agent,
  host,
  model,
  intentCoverage,
}) {
  return {
    identity,
    title,
    completedAt,
    ...(developer === undefined ? {} : { developer }),
    ...(agent === undefined ? {} : { agent }),
    ...(host === undefined ? {} : { host }),
    ...(model === undefined ? {} : { model }),
    ...(intentCoverage === undefined ? {} : { intentCoverage }),
  };
}

/**
 * @param {{ identity: string, title: string, completedAt: string,
 *   developer?: string | undefined, agent?: string | undefined,
 *   host?: string | undefined, model?: string | undefined,
 *   intentCoverage?: IntentCoverage | undefined }} facts
 */
export function renderDoneRecord(facts) {
  const error = recordFactsError(facts);
  if (error) throw new Error(error);
  const record = { schemaVersion: 1, ...doneRecordFacts(facts) };
  return `${JSON.stringify(record, null, 2)}\n`;
}

// Reads published record text back into the facts renderDoneRecord takes:
// { ok: true, record } or { ok: false, error }. Unrecorded facts stay absent.
function parseDoneRecord(text) {
  let data;
  try {
    data = JSON.parse(text);
  } catch {
    return { ok: false, error: "done record is not JSON" };
  }
  if (data === null || typeof data !== "object" || data.schemaVersion !== 1)
    return { ok: false, error: "done record schemaVersion must be 1" };
  const error = recordFactsError(data);
  if (error) return { ok: false, error };
  return { ok: true, record: doneRecordFacts(data) };
}

// Reads the record published as `fileName` as parseDoneRecord does, and also
// refuses text whose identity belongs to another file name.
export function parseDoneRecordFile(fileName, text) {
  const read = parseDoneRecord(text);
  if (read.ok && doneRecordFileName(read.record.identity) !== fileName)
    return { ok: false, error: "done record names another identity" };
  return read;
}

// Whether a record completed at `completedAt` is still inside the window at
// `now` (a Date): completed no more than doneRecordWindowDays before it.
export function isWithinDoneWindow(completedAt, now) {
  return (
    now.getTime() - Date.parse(completedAt) <=
    doneRecordWindowDays * dayMilliseconds
  );
}

// Refuses a new claim on `identity` while a done record names it. Records are
// found by name: `recordText` is whatever the caller's source holds at
// doneRecordPath(identity) beside its backlog (the working tree, or a
// published revision), or null when that file is absent. A record there that
// cannot be read also refuses, since nothing then shows the identity unused.
export function requireUncompletedIdentity(identity, recordText) {
  if (recordText === null || recordText === undefined) return;
  const path = doneRecordPath(identity);
  const read = parseDoneRecordFile(doneRecordFileName(identity), recordText);
  if (!read.ok)
    throw new BacklogError(
      `Done record ${path} for identity "${identity}" cannot be read ` +
        `(${read.error}), so nothing shows that identity unused. Repair the ` +
        `record, or allocate a different identity for this work.`,
    );
  const { title, completedAt } = read.record;
  throw new BacklogError(
    `Identity "${identity}" names completed work: done record ${path} ` +
      `records "${title}", completed at ${completedAt}. A completed ` +
      `identity is never claimed again; allocate a different identity for ` +
      `this work.`,
  );
}
