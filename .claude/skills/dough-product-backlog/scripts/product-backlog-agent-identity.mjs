// Git author identity and the path spelling of its published assignment profile.
// Pure; recognized names come from the assignment rotation.
import { knownAgentNames } from "./product-backlog-agent-rotation.mjs";

// Profiles live beside the backlog, one file per active agent.
export const agentProfileDirectory = "agents";

export function agentIdentity(name) {
  if (!knownAgentNames.includes(name))
    throw new Error(`unknown agent name: ${name}`);
  const lower = name.toLowerCase();
  return {
    name,
    agent: `${name}-chan`,
    email: `${lower}-chan@example.org`,
    path: `${agentProfileDirectory}/${lower}-chan.json`,
  };
}

// The known name (any collection) whose agent (as a profile or Git author
// spells it, such as "Yui-chan") is `agent`, or undefined when `agent` is in
// no collection.
export function agentNameOf(agent) {
  return knownAgentNames.find((name) => agentIdentity(name).agent === agent);
}
