// The published assignment profile: Taken execution or
// preparation of a queued story. No filesystem, Git, or Node-only imports.
import {
  agentIdentity,
  agentNameOf,
  agentProfileDirectory,
} from "./product-backlog-agent-identity.mjs";
import { knownAgentNames } from "./product-backlog-agent-rotation.mjs";

// Hosts an agent may report, and the execution modes a Take records. The
// `const` annotations keep each list's literal values for typed readers.
export const agentHosts = Object.freeze(
  /** @type {const} */ (["claude", "codex", "cursor"]),
);
export const agentModes = Object.freeze(
  /** @type {const} */ (["trunk", "story-branch"]),
);
// What an assignment is for. An execution profile written before activities
// existed records none and reads as execution; only preparation is spelled.
const agentActivities = Object.freeze(
  /** @type {const} */ (["execution", "preparation"]),
);

// The known name (any collection) a profile file belongs to, or undefined
// when the file name is not an agent profile.
export function profileAgentName(fileName) {
  const path = `${agentProfileDirectory}/${fileName}`;
  return knownAgentNames.find((name) => agentIdentity(name).path === path);
}

// Host and model are what the agent reports; either may be unrecorded. Returns
// why a reported value cannot be recorded, or undefined when both can.
export function agentReportError({ host, model }) {
  if (host !== undefined && !agentHosts.includes(host))
    return `host must be one of ${agentHosts.join(", ")}`;
  if (model !== undefined && (typeof model !== "string" || model.trim() === ""))
    return "model must be non-empty text when recorded";
  return undefined;
}

const nonEmptyText = (value) => typeof value === "string" && value !== "";

// Why a profile's work facts cannot be recorded, or undefined when they can.
// Rendering and reading a profile apply the same rules. Preparation records
// no execution mode or branch: it has none to record.
function profileFactsError({ identity, activity, mode, branch, host, model }) {
  if (!nonEmptyText(identity))
    return "agent profile requires a work item identity";
  if (!agentActivities.includes(activity))
    return `unknown assignment activity: ${activity}`;
  if (activity === "preparation") {
    if (mode !== undefined || branch !== undefined)
      return "preparation profile records no execution mode or branch";
  } else {
    if (!agentModes.includes(mode)) return `unknown execution mode: ${mode}`;
    if (!nonEmptyText(branch)) return "agent profile requires branch context";
  }
  return agentReportError({ host, model });
}

// Execution profiles keep their original spelling, without an activity field.
/**
 * @param {{ name: string, identity: string,
 *   activity?: string | undefined, mode?: string | undefined,
 *   branch?: string | undefined, host?: string | undefined,
 *   model?: string | undefined }} facts
 */
export function renderAgentProfile({
  name,
  identity,
  activity = "execution",
  mode,
  branch,
  host,
  model,
}) {
  const { agent, email } = agentIdentity(name);
  const factsError = profileFactsError({
    identity,
    activity,
    mode,
    branch,
    host,
    model,
  });
  if (factsError) throw new Error(factsError);
  const profile = {
    schemaVersion: 1,
    agent,
    email,
    ...(activity === "preparation"
      ? { activity, identity }
      : { identity, mode, branch }),
    ...(host === undefined ? {} : { host }),
    ...(model === undefined ? {} : { model }),
  };
  return `${JSON.stringify(profile, null, 2)}\n`;
}

// Reads published profile text back into the facts renderAgentProfile takes,
// always naming the activity. Returns { ok: true, profile } or
// { ok: false, error } when the text is not a readable profile; unrecorded
// host and model, and preparation's absent mode and branch, stay absent.
export function parseAgentProfile(text) {
  let data;
  try {
    data = JSON.parse(text);
  } catch {
    return { ok: false, error: "profile is not JSON" };
  }
  if (data === null || typeof data !== "object" || data.schemaVersion !== 1)
    return { ok: false, error: "profile schemaVersion must be 1" };
  const name = agentNameOf(data.agent);
  if (!name) return { ok: false, error: `unknown agent: ${data.agent}` };
  if (data.email !== agentIdentity(name).email)
    return { ok: false, error: `email does not belong to ${data.agent}` };
  const { identity, activity = "execution", mode, branch, host, model } = data;
  const facts = { identity, activity, mode, branch, host, model };
  const factsError = profileFactsError(facts);
  if (factsError) return { ok: false, error: factsError };
  return {
    ok: true,
    profile: {
      name,
      identity,
      activity,
      ...(activity === "preparation" ? {} : { mode, branch }),
      ...(host === undefined ? {} : { host }),
      ...(model === undefined ? {} : { model }),
    },
  };
}

// Reads the profile published in the file named `fileName` (a name in the
// profile directory) as parseAgentProfile does, and also refuses text that
// names another agent than the one the file belongs to: that profile is
// unreadable for the file's name and assigns no one else.
export function parseAgentProfileFile(fileName, text) {
  const read = parseAgentProfile(text);
  if (read.ok && profileAgentName(fileName) !== read.profile.name)
    return { ok: false, error: "profile names another agent" };
  return read;
}
