// The line formats a job's outcomes and times reports use
// (ci-proof-fragments.mjs): `<status><TAB><check>` and
// `<seconds><TAB><check>` lines, and the entry that owns each check path.
// Node built-ins only, like the rest of the collector (ci-proof-summary.mjs).

// The most specific of ENTRIES whose path contains CHECK, if any.
export function owningEntry(entries, check) {
  const owners = entries.filter(
    (entry) => check === entry || check.startsWith(`${entry}/`),
  );
  return owners.sort((left, right) => right.length - left.length)[0];
}

// Walks TEXT's non-empty `<left><TAB><check>` lines. KIND and LEFT name the
// format in parse errors (for example "outcomes" / "<status>").
export function forEachTabLine(text, kind, left, visit) {
  for (const [index, line] of text.split("\n").entries()) {
    if (line === "") continue;
    const tab = line.indexOf("\t");
    if (tab <= 0 || tab === line.length - 1) {
      throw new Error(`${kind} line ${index + 1} is not ${left}<TAB><check>`);
    }
    visit(line.slice(0, tab), line.slice(tab + 1), index + 1);
  }
}

// Sum milliseconds and count timings by check path, one
// `<seconds><TAB><check path>` line per timed check. Paths in no entry
// contribute to none.
export function checkTimes(text, entries) {
  const times = new Map();
  forEachTabLine(text, "times", "<seconds>", (secondsText, check, line) => {
    const seconds = Number(secondsText);
    if (!Number.isFinite(seconds) || seconds < 0) {
      throw new Error(
        `times line ${line} is not a non-negative number of seconds`,
      );
    }
    if (owningEntry(entries, check) === undefined) return;
    const time = times.get(check) ?? { durationMs: 0, timedChecks: 0 };
    times.set(check, {
      durationMs: time.durationMs + seconds * 1000,
      timedChecks: time.timedChecks + 1,
    });
  });
  return times;
}

// Per-entry summed milliseconds of TIMES; only entries that own at least one
// times line appear.
export function durationsOf(times, entries) {
  const durations = new Map();
  for (const [check, { durationMs }] of times) {
    const entry = owningEntry(entries, check);
    durations.set(entry, (durations.get(entry) ?? 0) + durationMs);
  }
  return durations;
}
