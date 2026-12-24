// Reads and writes one published file as Git objects. A checkout could apply
// filters or follow links, and a published document must keep every byte its
// writer did not change.
import { gitExecutable } from "../../dough-execute-plan/scripts/git-executable.mjs";
import {
  exec,
  execWithInput,
  git,
} from "../../dough-execute-plan/scripts/publication-git.mjs";

// The regular file at `path` in `revision`, as its mode and UTF-8 text, or
// undefined when there is none.
export async function readRegularFile(cwd, revision, path) {
  const { stdout } = await git(
    cwd,
    "--literal-pathspecs",
    "ls-tree",
    "-z",
    revision,
    "--",
    path,
  );
  const match = /^(100644|100755) blob ([a-f0-9]+)\t/.exec(stdout);
  if (!match || stdout.slice(match[0].length) !== `${path}\0`) {
    return undefined;
  }
  const blob = await exec(
    await gitExecutable({ cwd }),
    ["cat-file", "blob", match[2]],
    { cwd, encoding: "buffer" },
  );
  const text = new TextDecoder("utf-8", { fatal: true, ignoreBOM: true });
  return { mode: match[1], source: text.decode(blob.stdout) };
}

// Commits `file` at `path` on `parent`, leaving every other path as it was.
export async function commitFile(cwd, { parent, path, file, message }) {
  const blob = await execWithInput(
    await gitExecutable({ cwd }),
    ["hash-object", "-w", "--stdin"],
    { cwd },
    file.source,
  );
  await git(cwd, "read-tree", parent);
  await git(
    cwd,
    "update-index",
    "--cacheinfo",
    file.mode,
    blob.stdout.trim(),
    path,
  );
  const tree = (await git(cwd, "write-tree")).stdout.trim();
  const commit = await git(
    cwd,
    "commit-tree",
    tree,
    "-p",
    parent,
    "-m",
    message,
  );
  return commit.stdout.trim();
}
