import {
  mkdirSync,
  renameSync,
  rmdirSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { dirname } from "node:path";

const lockRetryMs = 10;
const lockStaleMs = 10_000;

// Holds the lock directory beside the file for synchronous file operations.
// A lock left by an interrupted writer can be taken over once it is stale.
export function withFileLock(file, work) {
  const lock = `${file}.lock`;
  mkdirSync(dirname(file), { recursive: true });
  for (;;) {
    try {
      mkdirSync(lock);
      break;
    } catch (error) {
      if (error.code !== "EEXIST") throw error;
      try {
        if (Date.now() - statSync(lock).mtimeMs > lockStaleMs) rmdirSync(lock);
      } catch {
        // Released meanwhile; try again.
      }
      Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, lockRetryMs);
    }
  }
  try {
    return work();
  } finally {
    rmdirSync(lock);
  }
}

// Writes the file whole, so a reader never sees it partly written.
export function writeWhole(file, text) {
  const draft = `${file}.${process.pid}.tmp`;
  writeFileSync(draft, text);
  renameSync(draft, file);
}
