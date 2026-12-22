// The project a lead reading reads (./ci-proof-leads.mjs): its checkout
// root, its configured CI (../../dough-execute-plan/scripts/
// ci-project-configuration.mjs) and repository, the requested revision, its
// Intent locations, which are the default scope.
import { readFileSync } from "node:fs";
import { join } from "node:path";
import { readCiConfiguration } from "../../dough-execute-plan/scripts/ci-project-configuration.mjs";
import * as revisions from "./ci-proof-revisions.mjs";

const settingsPath = ".planning/open-dough.json";

// The Intent locations ROOT's settings declare, in their order.
function intentLocations(root) {
  let settings;
  try {
    settings = JSON.parse(readFileSync(join(root, settingsPath), "utf8"));
  } catch {
    return [];
  }
  const locations = settings?.intent?.locations;
  return Array.isArray(locations)
    ? locations.filter((at) => typeof at?.path === "string" && at.path)
    : [];
}

// A scope path as a repository path: no leading `./` or trailing `/`.
const repositoryPath = (path) => path.replace(/^\.\//, "").replace(/\/+$/, "");

export async function projectOf(request, gitHub) {
  const root = await revisions.checkoutRoot(request.directory);
  const settings = readCiConfiguration(root);
  const spec = request.revision ?? "HEAD";
  const revision = await revisions.resolvedRevision(root, spec);
  const repository =
    request.repository ?? (await revisions.originRepository(root));
  if (repository === undefined)
    throw new Error("the origin remote names no OWNER/REPO; pass --repository");
  const ci =
    settings.adapter === undefined
      ? { repository, workflow: settings.workflow, gitHub }
      : {
          repository,
          adapter: settings.adapter,
          branch: await revisions.defaultBranch(root),
          root,
        };
  const locations = intentLocations(root);
  let scope;
  if (request.scope?.length) scope = request.scope.map(repositoryPath);
  else if (locations.length > 0)
    scope = locations.map((at) => at.id ?? at.path);
  return { root, requested: { spec, revision }, ci, scope };
}
