// Records an agent's evidenced consumer judgment, never infers it
// from prose or from the disappearance of a supplier's active home.
import { resolve } from "node:path";
import { discoverConsumers } from "./product-backlog-dependency-consumers.mjs";
import { supplierCompletion } from "./product-backlog-dependency-completion.mjs";
import { BacklogError, requireField } from "./product-backlog-refusal.mjs";
import { applyToFile, readFile } from "./product-backlog-store.mjs";
import { pathFor } from "./product-backlog-story-dependencies-command.mjs";
import { dependencyAgreement } from "./product-backlog-story-state-basis.mjs";
import {
  normalizeStoryDependency,
  readStoryDependencies,
  updateStoryDependency,
} from "./product-backlog-story-dependencies.mjs";

function agreement(entry) {
  return JSON.stringify(dependencyAgreement(entry));
}

function correctedResolution(held, resolution) {
  if (!held.resolution) return resolution;
  // Keep the original recoverable locator and accepted history. The new
  // judgment and its separately validated evidence stay in this same record.
  return {
    ...held.resolution,
    summary: `${held.resolution.summary}\nAgreement correction using ${resolution.revision}:${resolution.path}:\n${resolution.summary}`,
  };
}

// The agent's judgment as recorded: an agreement correction must be an
// evidenced satisfied judgment, and every outcome names its supplier evidence.
export function judgedDependency(payload, identity, correcting) {
  const dependency = normalizeStoryDependency(payload, identity);
  if (correcting && dependency.state !== "satisfied")
    throw new BacklogError(
      "Agreement correction requires an evidenced satisfied condition judgment. Retain the agreement until its revised condition is proved. Nothing was written.",
    );
  if (!dependency.resolution)
    throw new BacklogError(
      "resolve-dependency requires recoverable supplier outcome evidence, including for an unresolved consumer. " +
        "Add resolution.revision (full before-cleanup SHA), resolution.path (repository-relative supplier home with its anchor if applicable), and resolution.summary (verification and outcome) to the JSON supplied with --dependency-file. " +
        "Pass the accepted integration SHA with --accepted-revision. Nothing was written.",
    );
  return dependency;
}

// The consumer home after recording a judged dependency with its validated
// supplier evidence: the agreement must be as read unless it is being
// corrected, a correction never retargets the supplier home, and a repeat
// visit preserves a satisfied record byte for byte.
export function resolvedAgreement(source, request) {
  const { link, dependency, resolution, correcting } = request;
  const current = readStoryDependencies(source, link);
  const held = current.dependencies.find(
    (entry) => entry.supplier.identity === dependency.supplier.identity,
  );
  const changed = held && agreement(held) !== agreement(dependency);
  if (
    current.basis !== request.expectedBasis ||
    !held ||
    (!correcting && changed)
  )
    throw new BacklogError(
      "Consumer agreement changed since it was read. Reread its condition before resolving. Nothing was written.",
    );
  if (held.supplier.href !== dependency.supplier.href)
    throw new BacklogError(
      "Agreement correction cannot retarget the existing supplier canonical home. Nothing was written.",
    );
  if (held.state === "satisfied" && !changed) return { source, state: current };
  return updateStoryDependency(source, {
    identity: request.identity,
    href: link,
    expectedBasis: current.basis,
    dependency: {
      ...dependency,
      resolution: changed ? correctedResolution(held, resolution) : resolution,
    },
  });
}

export async function resolveDependency(file, values) {
  for (const field of [
    "identity",
    "link",
    "dependency-file",
    "expect-dependencies",
  ])
    requireField(values[field], field);
  let payload;
  try {
    payload = JSON.parse(
      readFile(
        resolve(values["dependency-file"]),
        "Dependency input file not found.",
      ),
    );
  } catch (error) {
    throw new BacklogError(
      `Resolution input must be valid JSON: ${error.message}`,
    );
  }
  const correcting = values["correct-agreement"] === true;
  const dependency = judgedDependency(payload, values.identity, correcting);
  const discovery = discoverConsumers(file, dependency.supplier.identity);
  const consumer = discovery.consumers.find(
    (entry) => entry.identity === values.identity && entry.href === values.link,
  );
  if (!consumer)
    throw new BacklogError(
      "Selected consumer relationship is missing, unreadable, or ambiguous. " +
        "From the same checkout, run visit-consumers with the supplier identity in --supplier-identity. Reuse --accepted-revision, --remote, --target, and any supplied --file. Resolve any reported discovery problems. " +
        "Once you find the existing agreement, use its consumer identity and href for --identity and --link. Reread it with read-dependencies using that --link and the same backlog file, then use its current basis for --expect-dependencies. Nothing was written.",
    );
  const resolution = await supplierCompletion(file, dependency, values);
  let outcome;
  await applyToFile(
    pathFor(file, values.link),
    (source) => {
      const resolved = resolvedAgreement(source, {
        identity: values.identity,
        link: values.link,
        expectedBasis: values["expect-dependencies"],
        dependency,
        resolution,
        correcting,
      });
      outcome = resolved.state;
      return resolved.source;
    },
    "Consumer canonical home not found.",
  );
  console.log(JSON.stringify(outcome, null, 2));
}
