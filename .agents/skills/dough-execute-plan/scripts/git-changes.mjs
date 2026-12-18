// Git change discovery for implicated refactoring.
// Renames stay as deletion/addition so both paths participate in scope.
import { statSync } from "node:fs";
import { resolve } from "node:path";

const DIFF = ["-c", "core.quotePath=false", "diff", "--no-renames"];
const paths = (output) => output.split("\0").filter(Boolean);

function diffNames(git, root, args) {
  return paths(git(root, [...DIFF, "--name-only", "-z", ...args, "--"]));
}

function untrackedPaths(git, root) {
  return paths(git(root, ["ls-files", "-z", "--others", "--exclude-standard"]));
}

function workingPaths(git, root) {
  return [
    ...diffNames(git, root, []),
    ...diffNames(git, root, ["--cached"]),
    ...untrackedPaths(git, root),
  ];
}

export function currentSourcePaths(project, paths) {
  return paths.filter((path) => {
    try {
      return statSync(resolve(project, path)).isFile();
    } catch (error) {
      if (error.code === "ENOENT" || error.code === "ENOTDIR") return false;
      throw error;
    }
  });
}

// Include index and worktree independently: an unstaged reversal of a staged
// edit still implicates that source. Only supplied commits add committed scope.
export function changedForRefactoring(git, root, committed = []) {
  const changed = workingPaths(git, root);
  for (const revision of committed) {
    if (revision.includes("..")) {
      if (revision.startsWith("-"))
        throw new Error("Supply a Git revision range, not options");
      changed.push(...diffNames(git, root, [revision]));
      continue;
    }
    const sha = git(root, [
      "rev-parse",
      "--verify",
      "--end-of-options",
      `${revision}^{commit}`,
    ]).trim();
    changed.push(
      ...paths(
        git(root, [
          "diff-tree",
          "--root",
          "--no-commit-id",
          "--name-only",
          "-z",
          "--no-renames",
          "-r",
          "-m",
          "--first-parent",
          sha,
          "--",
        ]),
      ),
    );
  }
  return [...new Set(changed)].sort();
}
