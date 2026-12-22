// One local JSON file at a Git path, such as `open-dough/session-record`, so
// each worktree keeps its own. Reading an absent file gives undefined;
// replacing writes the file whole so an interruption leaves the previous
// content intact; removing an absent file is a no-op.
import { execFileSync } from "node:child_process";
import { mkdirSync, readFileSync, rmSync } from "node:fs";
import { dirname, resolve } from "node:path";
import { withFileLock, writeWhole } from "./locked-file.mjs";

function storePath(workspace, gitPath) {
  const found = execFileSync("git", ["rev-parse", "--git-path", gitPath], {
    cwd: workspace,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  });
  return resolve(workspace, found.trim());
}

function readJson(file) {
  try {
    return JSON.parse(readFileSync(file, "utf8"));
  } catch (error) {
    if (error.code === "ENOENT") return undefined;
    throw error;
  }
}

export function readGitPathJson(workspace, gitPath) {
  return readJson(storePath(workspace, gitPath));
}

function writeJson(file, value) {
  writeWhole(file, `${JSON.stringify(value, null, 2)}\n`);
  return value;
}

export function replaceGitPathJson(workspace, gitPath, value) {
  const file = storePath(workspace, gitPath);
  mkdirSync(dirname(file), { recursive: true });
  return writeJson(file, value);
}

// Resolves the Git path before the hold and supplies synchronous operations
// on that file for as long as the caller holds its writer lock.
export function withGitPathJsonLock(workspace, gitPath, change) {
  const file = storePath(workspace, gitPath);
  return withFileLock(file, () =>
    change({
      read: () => readJson(file),
      write: (value) => writeJson(file, value),
    }),
  );
}

export function removeGitPathJson(workspace, gitPath) {
  rmSync(storePath(workspace, gitPath), { force: true });
}
