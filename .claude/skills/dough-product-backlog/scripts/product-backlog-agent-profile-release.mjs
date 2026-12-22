import { existsSync, readdirSync, readFileSync, rmSync } from "node:fs";
import { join } from "node:path";
import {
  agentIdentity,
  agentProfileDirectory,
} from "./product-backlog-agent-identity.mjs";
import {
  parseAgentProfile,
  profileAgentName,
} from "./product-backlog-agent-profile.mjs";

// Removes every readable agent profile beside the backlog whose
// identity is the completed one, and returns each removed path relative to
// that directory with the profile it held. An unreadable profile names no
// identity, so it is left for a person to read.
export function releaseAgentProfiles(backlogDirectory, identity) {
  const directory = join(backlogDirectory, agentProfileDirectory);
  if (!existsSync(directory)) return [];
  const released = [];
  for (const fileName of readdirSync(directory).sort()) {
    const name = profileAgentName(fileName);
    if (name === undefined) continue;
    const { path } = agentIdentity(name);
    const read = parseAgentProfile(
      readFileSync(join(backlogDirectory, path), "utf8"),
    );
    if (read.ok && read.profile.identity === identity) {
      rmSync(join(backlogDirectory, path));
      released.push({ path, profile: read.profile });
    }
  }
  return released;
}
